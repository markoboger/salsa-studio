"""End-to-end training, strict video-level cross-validation, and Salsa Studio artifact export."""

from __future__ import annotations

import argparse
import json
from datetime import datetime, timezone
from pathlib import Path
from typing import Dict, List, Optional, Tuple

import numpy as np
import torch
import torch.nn as nn
from torch.utils.data import DataLoader, TensorDataset

from .active_learning import (
    build_labeled_sample,
    load_active_learning_labels,
    predict_heuristic,
)
from .augment import (
    CATEGORIES,
    CATEGORY_TO_ID,
    DIRECTIONS,
    FEET,
    PIVOT_ID_TO_DEG,
    PIVOT_TO_ID,
    PIVOTS,
    BarSample,
    augment_training_samples,
)
from .hand_analysis import analyze_clip_hands
from .features import BarWindow, NUM_FEATURES, extract_clip_windows, load_manifest
from .model import BarSequenceClassifier, IsolatedCountMLP
from .splits import verify_no_video_leakage, video_level_kfold


def _set_seed(seed: int) -> None:
    np.random.seed(seed)
    torch.manual_seed(seed)


def _compute_norm_stats(samples: List[BarSample]) -> Tuple[np.ndarray, np.ndarray]:
    arr = np.concatenate([s.features for s in samples], axis=0)
    mean = arr.mean(axis=0).astype(np.float32)
    std = arr.std(axis=0).astype(np.float32)
    std = np.where(std < 1e-5, 1.0, std).astype(np.float32)
    return mean, std


def _samples_to_tensors(
    samples: List[BarSample],
    mean: np.ndarray,
    std: np.ndarray,
) -> Tuple[torch.Tensor, torch.Tensor, torch.Tensor, torch.Tensor, torch.Tensor, torch.Tensor]:
    x = np.stack([(s.features - mean) / std for s in samples], axis=0)
    y_cat = np.stack([s.cat_labels for s in samples], axis=0)
    y_foot = np.stack([s.foot_labels for s in samples], axis=0)
    y_dir = np.stack([s.dir_labels for s in samples], axis=0)
    y_piv = np.stack([s.pivot_labels for s in samples], axis=0)
    w = np.stack([s.sample_weight for s in samples], axis=0)
    return (
        torch.from_numpy(x),
        torch.from_numpy(y_cat),
        torch.from_numpy(y_foot),
        torch.from_numpy(y_dir),
        torch.from_numpy(y_piv),
        torch.from_numpy(w),
    )


def _train_model(
    model: nn.Module,
    train_samples: List[BarSample],
    epochs: int = 110,
    lr: float = 4e-3,
    batch_size: int = 32,
    seed: int = 42,
) -> Tuple[nn.Module, np.ndarray, np.ndarray]:
    _set_seed(seed)
    mean, std = _compute_norm_stats(train_samples)
    x, y_cat, y_foot, y_dir, y_piv, w = _samples_to_tensors(train_samples, mean, std)
    ds = TensorDataset(x, y_cat, y_foot, y_dir, y_piv, w)
    loader = DataLoader(ds, batch_size=min(batch_size, len(ds)), shuffle=True)

    opt = torch.optim.AdamW(model.parameters(), lr=lr, weight_decay=1e-2)
    ce = nn.CrossEntropyLoss(reduction="none")

    model.train()
    for _ in range(epochs):
        for bx, bc, bf, bd, bp, bw in loader:
            opt.zero_grad()
            lc, lf, ld, lp = model(bx)
            bw_flat = bw.reshape(-1)
            loss_c = (ce(lc.reshape(-1, lc.size(-1)), bc.reshape(-1)) * bw_flat).mean()
            loss_f = (ce(lf.reshape(-1, lf.size(-1)), bf.reshape(-1)) * bw_flat).mean()
            loss_d = (ce(ld.reshape(-1, ld.size(-1)), bd.reshape(-1)) * bw_flat).mean()
            loss_p = (ce(lp.reshape(-1, lp.size(-1)), bp.reshape(-1)) * bw_flat).mean()
            loss = loss_c + 0.8 * loss_f + 0.8 * loss_d + 0.8 * loss_p
            loss.backward()
            opt.step()

    model.eval()
    return model, mean, std


@torch.no_grad()
def _predict_samples(
    model: nn.Module,
    samples: List[BarSample],
    mean: np.ndarray,
    std: np.ndarray,
) -> Tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    x, _, _, _, _, _ = _samples_to_tensors(samples, mean, std)
    lc, lf, ld, lp = model(x)
    pc = torch.softmax(lc, dim=-1)
    cat_pred = pc.argmax(dim=-1).numpy()
    cat_conf = pc.max(dim=-1).values.numpy()
    foot_pred = lf.argmax(dim=-1).numpy()
    dir_pred = ld.argmax(dim=-1).numpy()
    pivot_pred = lp.argmax(dim=-1).numpy()
    return cat_pred, foot_pred, dir_pred, pivot_pred, cat_conf


def compute_metrics(
    cat_true: np.ndarray,
    cat_pred: np.ndarray,
    foot_true: np.ndarray,
    foot_pred: np.ndarray,
    dir_true: np.ndarray,
    dir_pred: np.ndarray,
    pivot_true: np.ndarray,
    pivot_pred: np.ndarray,
) -> Dict[str, float]:
    ct = cat_true.reshape(-1)
    cp = cat_pred.reshape(-1)
    ft = foot_true.reshape(-1)
    fp = foot_pred.reshape(-1)
    dt = dir_true.reshape(-1)
    dp = dir_pred.reshape(-1)
    pt = pivot_true.reshape(-1)
    pp = pivot_pred.reshape(-1)

    pause_id = CATEGORY_TO_ID["Pause"]
    true_is_step = ct != pause_id
    pred_is_step = cp != pause_id

    sn_acc = float(np.mean(true_is_step == pred_is_step))
    tp = int(np.sum(true_is_step & pred_is_step))
    fp_n = int(np.sum((~true_is_step) & pred_is_step))
    fn_n = int(np.sum(true_is_step & (~pred_is_step)))
    prec = tp / max(1, tp + fp_n)
    rec = tp / max(1, tp + fn_n)
    sn_f1 = 2 * prec * rec / max(1e-8, prec + rec)

    neutral_mask = ~true_is_step
    neutral_recall = float(np.mean((~pred_is_step)[neutral_mask])) if np.any(neutral_mask) else 1.0
    step_recall = float(np.mean(pred_is_step[true_is_step])) if np.any(true_is_step) else 1.0

    zero_piv = PIVOT_TO_ID["0"]
    piv_acc = float(np.mean(pt == pp))
    nz_mask = pt != zero_piv
    piv_nz_recall = float(np.mean((pp != zero_piv)[nz_mask])) if np.any(nz_mask) else 1.0

    return {
        "step_vs_neutral_accuracy": round(sn_acc, 4),
        "step_vs_neutral_f1": round(sn_f1, 4),
        "step_recall": round(step_recall, 4),
        "neutral_recall": round(neutral_recall, 4),
        "category_accuracy": round(float(np.mean(ct == cp)), 4),
        "foot_accuracy": round(float(np.mean(ft == fp)), 4),
        "direction_accuracy": round(float(np.mean(dt == dp)), 4),
        "pivot_accuracy": round(piv_acc, 4),
        "pivot_nonzero_recall": round(piv_nz_recall, 4),
        "total_counts": int(len(ct)),
    }


def evaluate_video_level_cv(
    windows: List[BarWindow],
    corrections: Dict,
    seed: int = 42,
    epochs: int = 110,
) -> Dict[str, Dict[str, float]]:
    agg_samples = [build_labeled_sample(w, corrections, use_frame_features=False) for w in windows]
    frm_samples = [build_labeled_sample(w, corrections, use_frame_features=True) for w in windows]
    video_ids = [w.video_id for w in windows]
    splits = video_level_kfold(video_ids, n_splits=min(5, len(set(video_ids))), seed=seed)

    h_cats, h_foots, h_dirs, h_pivs = [], [], [], []
    for w in windows:
        hc, hf, hd, hp = predict_heuristic(w)
        h_cats.append(hc)
        h_foots.append(hf)
        h_dirs.append(hd)
        h_pivs.append(hp)
    y_cat_all = np.stack([s.cat_labels for s in agg_samples])
    y_foot_all = np.stack([s.foot_labels for s in agg_samples])
    y_dir_all = np.stack([s.dir_labels for s in agg_samples])
    y_piv_all = np.stack([s.pivot_labels for s in agg_samples])
    heuristic_metrics = compute_metrics(
        y_cat_all, np.stack(h_cats), y_foot_all, np.stack(h_foots), y_dir_all, np.stack(h_dirs), y_piv_all, np.stack(h_pivs)
    )

    def _run_cv(samples: List[BarSample], model_cls, use_aug: bool) -> Dict[str, float]:
        oof_cat = np.zeros((len(samples), 8), dtype=np.int64)
        oof_foot = np.zeros((len(samples), 8), dtype=np.int64)
        oof_dir = np.zeros((len(samples), 8), dtype=np.int64)
        oof_piv = np.zeros((len(samples), 8), dtype=np.int64)
        for fold_i, (tr_idx, va_idx) in enumerate(splits):
            verify_no_video_leakage(video_ids, tr_idx, va_idx)
            tr = [samples[i] for i in tr_idx]
            va = [samples[i] for i in va_idx]
            if use_aug:
                tr = augment_training_samples(tr, enable_mirror=True, time_stretch_copies=2, seed=seed + fold_i)
            model = model_cls(in_features=NUM_FEATURES)
            model, mean, std = _train_model(model, tr, epochs=epochs, seed=seed + fold_i)
            pc, pf, pd, pp, _ = _predict_samples(model, va, mean, std)
            for j, idx in enumerate(va_idx):
                oof_cat[idx] = pc[j]
                oof_foot[idx] = pf[j]
                oof_dir[idx] = pd[j]
                oof_piv[idx] = pp[j]
        return compute_metrics(y_cat_all, oof_cat, y_foot_all, oof_foot, y_dir_all, oof_dir, y_piv_all, oof_piv)

    frame_mlp_metrics = _run_cv(frm_samples, IsolatedCountMLP, use_aug=False)
    per_count_mlp_metrics = _run_cv(agg_samples, IsolatedCountMLP, use_aug=False)
    seq_metrics = _run_cv(agg_samples, BarSequenceClassifier, use_aug=True)

    return {
        "heuristic_baseline": heuristic_metrics,
        "frame_level_mlp": frame_mlp_metrics,
        "per_count_mlp": per_count_mlp_metrics,
        "sequence_model": seq_metrics,
    }


def run_pipeline(
    repo_root: Path,
    manifest_path: Optional[Path] = None,
    labels_path: Optional[Path] = None,
    predictions_out: Optional[Path] = None,
    artifacts_dir: Optional[Path] = None,
    epochs: int = 110,
    seed: int = 42,
) -> dict:
    manifest_path = manifest_path or (repo_root / "tools/ml/clips_manifest.json")
    labels_path = labels_path or (repo_root / "tools/ml/active_learning_labels.json")
    predictions_out = predictions_out or (repo_root / "web/public/mocap/step_classifier_predictions.json")
    artifacts_dir = artifacts_dir or (repo_root / "tools/ml/artifacts")
    artifacts_dir.mkdir(parents=True, exist_ok=True)

    clips = load_manifest(manifest_path, repo_root)
    if len(clips) < 2:
        raise RuntimeError(f"Expected at least 2 clips in {manifest_path}, found {len(clips)}")

    windows: List[BarWindow] = []
    hand_lookup = {}
    for clip in clips:
        windows.extend(extract_clip_windows(clip))
        for (role, bar, cnt), ha in analyze_clip_hands(clip).items():
            hand_lookup[(clip.figure_name, role, bar, cnt)] = ha

    corrections = load_active_learning_labels(labels_path)
    cv_metrics = evaluate_video_level_cv(windows, corrections, seed=seed, epochs=epochs)

    all_samples = [build_labeled_sample(w, corrections, use_frame_features=False) for w in windows]
    aug_all = augment_training_samples(all_samples, enable_mirror=True, time_stretch_copies=2, seed=seed)
    final_model = BarSequenceClassifier(in_features=NUM_FEATURES)
    final_model, mean, std = _train_model(final_model, aug_all, epochs=epochs, seed=seed)

    ckpt_path = artifacts_dir / "bar_sequence_model.pt"
    torch.save(
        {
            "state_dict": final_model.state_dict(),
            "mean": mean.tolist(),
            "std": std.tolist(),
            "num_features": NUM_FEATURES,
            "categories": list(CATEGORIES),
            "feet": list(FEET),
            "directions": list(DIRECTIONS),
            "pivots": list(PIVOTS),
        },
        ckpt_path,
    )

    cat_pred, foot_pred, dir_pred, pivot_pred, cat_conf = _predict_samples(final_model, all_samples, mean, std)
    predictions_list: List[dict] = []
    for i, s in enumerate(all_samples):
        for c in range(8):
            predictions_list.append(
                {
                    "figure": s.figure_name,
                    "role": s.role,
                    "bar": s.bar,
                    "count": c + 1,
                    "category": CATEGORIES[int(cat_pred[i, c])],
                    "foot": FEET[int(foot_pred[i, c])],
                    "direction": DIRECTIONS[int(dir_pred[i, c])],
                    "pivot": float(PIVOT_ID_TO_DEG[int(pivot_pred[i, c])]),
                    "confidence": round(float(cat_conf[i, c]), 4),
                    "handHold": (hand_lookup[(s.figure_name, s.role, s.bar, c + 1)].hand_hold or "None")
                    if (s.figure_name, s.role, s.bar, c + 1) in hand_lookup
                    else "None",
                    "handLevel": (hand_lookup[(s.figure_name, s.role, s.bar, c + 1)].hand_level or "None")
                    if (s.figure_name, s.role, s.bar, c + 1) in hand_lookup
                    else "None",
                    "handHoldChanged": bool(hand_lookup[(s.figure_name, s.role, s.bar, c + 1)].hand_hold_changed)
                    if (s.figure_name, s.role, s.bar, c + 1) in hand_lookup
                    else False,
                }
            )

    now = datetime.now(timezone.utc).isoformat()
    report = {
        "version": 2,
        "trainedAt": now,
        "model": "BarSequenceClassifier (1D-CNN + 2-layer Transformer over 8-count bar windows)",
        "splitStrategy": "strict_video_level_kfold",
        "augmentation": ["mirror_left_right_role", "time_stretch_jitter"],
        "clipsCount": len(clips),
        "barsCount": len(windows),
        "activeLearningCorrections": len(corrections),
        "metrics": cv_metrics,
    }
    (artifacts_dir / "metrics.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    web_payload = {
        **report,
        "predictions": predictions_list,
    }
    predictions_out.parent.mkdir(parents=True, exist_ok=True)
    predictions_out.write_text(json.dumps(web_payload, indent=2) + "\n", encoding="utf-8")
    return report


def main() -> None:
    parser = argparse.ArgumentParser(description="Train Salsa Studio 8-count sequence step classifier.")
    parser.add_argument("--repo-root", type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument("--manifest", type=Path, default=None)
    parser.add_argument("--labels", type=Path, default=None)
    parser.add_argument("--out", type=Path, default=None)
    parser.add_argument("--epochs", type=int, default=110)
    parser.add_argument("--seed", type=int, default=42)
    args = parser.parse_args()

    report = run_pipeline(
        repo_root=args.repo_root,
        manifest_path=args.manifest,
        labels_path=args.labels,
        predictions_out=args.out,
        epochs=args.epochs,
        seed=args.seed,
    )
    print(json.dumps(report, indent=2))


if __name__ == "__main__":
    main()
