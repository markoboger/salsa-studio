"""Unit and integration tests for Salsa Studio ML pipeline:
- Per-count feature aggregation
- Strict video-level splitting (including 88-video scaling)
- Data augmentation (mirroring label flips/invariance + time-stretching)
- 8-count sequence model
- Active-learning label merge and retraining loop
"""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest
import torch

from tools.ml.active_learning import (
    build_labeled_sample,
    load_active_learning_labels,
    merge_active_learning_labels,
)
from tools.ml.augment import (
    CATEGORY_TO_ID,
    DIRECTION_TO_ID,
    FOOT_TO_ID,
    PIVOT_TO_ID,
    PIVOTS,
    mirror_pivot_labels,
    quantize_pivot_deg,
    BarSample,
    augment_training_samples,
    mirror_direction_labels,
    mirror_features,
    mirror_foot_labels,
    mirror_sample,
    time_stretch_features,
    time_stretch_sample,
)
from tools.ml.features import (
    FEATURE_INDEX,
    NUM_FEATURES,
    extract_clip_windows,
    load_manifest,
)
from tools.ml.model import BarSequenceClassifier
from tools.ml.splits import (
    verify_no_video_leakage,
    video_level_holdout,
    video_level_kfold,
)
from tools.ml.train import run_pipeline

REPO_ROOT = Path(__file__).resolve().parents[3]


def _make_dummy_sample(video_id: str = "vid_01", role: str = "Leader", bar: int = 1) -> BarSample:
    rng = np.random.default_rng(7)
    feats = rng.normal(0.0, 0.3, size=(8, NUM_FEATURES)).astype(np.float32)
    # Set deterministic phase & role
    for c in range(8):
        feats[c, FEATURE_INDEX["phase_sin"]] = np.sin(2.0 * np.pi * c / 8.0)
        feats[c, FEATURE_INDEX["phase_cos"]] = np.cos(2.0 * np.pi * c / 8.0)
        feats[c, FEATURE_INDEX["role_follower"]] = 1.0 if role == "Follower" else 0.0
    feats[:, FEATURE_INDEX["l_foot_speed_mean"]] = 0.8
    feats[:, FEATURE_INDEX["r_foot_speed_mean"]] = 0.4
    feats[:, FEATURE_INDEX["l_foot_dright"]] = 0.15
    feats[:, FEATURE_INDEX["r_foot_dright"]] = -0.05
    feats[:, FEATURE_INDEX["l_foot_dyaw"]] = 0.25
    feats[:, FEATURE_INDEX["r_foot_dyaw"]] = -0.10
    feats[:, FEATURE_INDEX["pelvis_dyaw"]] = 0.30

    return BarSample(
        video_id=video_id,
        figure_name="TestFigure",
        role=role,
        bar=bar,
        features=feats,
        cat_labels=np.array([1, 2, 1, 0, 1, 2, 3, 0], dtype=np.int64),
        foot_labels=np.array([1, 2, 1, 0, 2, 1, 2, 0], dtype=np.int64),  # L,R,L,None,R,L,R,None
        dir_labels=np.array([1, 2, 3, 0, 4, 1, 3, 0], dtype=np.int64),  # Fwd,Back,Left,None,Right,Fwd,Left,None
        turn_deg=np.array([15.0, -20.0, 0.0, 0.0, 45.0, -10.0, 90.0, 0.0], dtype=np.float32),
        pivot_deg=np.array([0.0, 25.0, -15.0, 0.0, -30.0, 0.0, 60.0, 0.0], dtype=np.float32),
        sample_weight=np.ones(8, dtype=np.float32),
    )


def test_per_count_feature_aggregation_on_real_glb():
    clips = load_manifest(REPO_ROOT / "tools/ml/clips_manifest.json", REPO_ROOT)
    assert len(clips) >= 4
    windows = extract_clip_windows(clips[0])
    # 4 bars * 2 roles = 8 bar windows
    assert len(windows) == clips[0].bars * 2
    for w in windows:
        assert w.features.shape == (8, NUM_FEATURES)
        assert w.frame_features.shape == (8, NUM_FEATURES)
        assert np.all(np.isfinite(w.features))
        expected_role = 1.0 if w.role == "Follower" else 0.0
        assert np.allclose(w.features[:, FEATURE_INDEX["role_follower"]], expected_role)


def test_strict_video_level_kfold_and_88_video_scaling():
    # Simulate 88 videos * 2 dancers * 4 bars = 704 bar windows
    video_ids = [f"vid_{v:03d}" for v in range(88) for _ in range(8)]
    splits = video_level_kfold(video_ids, n_splits=5, seed=42)
    assert len(splits) == 5

    held_out_videos = set()
    for tr_idx, va_idx in splits:
        verify_no_video_leakage(video_ids, tr_idx, va_idx)
        tr_vids = {video_ids[i] for i in tr_idx}
        va_vids = {video_ids[i] for i in va_idx}
        assert tr_vids.isdisjoint(va_vids)
        assert len(tr_idx) + len(va_idx) == len(video_ids)
        held_out_videos |= va_vids

    # Every single one of the 88 videos is validated exactly once
    assert len(held_out_videos) == 88

    # Holdout split also guarantees zero leakage
    tr_h, va_h = video_level_holdout(video_ids, val_fraction=0.2, seed=42)
    verify_no_video_leakage(video_ids, tr_h, va_h)
    assert len({video_ids[i] for i in va_h}) == 18  # round(88 * 0.2) == 18


def test_verify_no_video_leakage_catches_overlap():
    video_ids = ["v1", "v1", "v2", "v2"]
    with pytest.raises(AssertionError, match="Video-level split leakage"):
        verify_no_video_leakage(video_ids, [0, 2], [1, 3])


def test_mirroring_feature_involution_and_label_flips():
    s = _make_dummy_sample(role="Leader")
    m = mirror_sample(s, flip_role=True)
    m2 = mirror_sample(m, flip_role=True)

    # Double mirroring must be exact identity
    assert np.allclose(m2.features, s.features, atol=1e-6)
    assert np.array_equal(m2.foot_labels, s.foot_labels)
    assert np.array_equal(m2.dir_labels, s.dir_labels)
    assert np.array_equal(m2.cat_labels, s.cat_labels)
    assert np.allclose(m2.turn_deg, s.turn_deg)
    assert np.allclose(m2.pivot_deg, s.pivot_deg)
    assert m2.role == s.role

    # Role flipped
    assert m.role == "Follower"
    assert np.allclose(m.features[:, FEATURE_INDEX["role_follower"]], 1.0)

    # Left <-> Right foot speed swap
    assert np.allclose(m.features[:, FEATURE_INDEX["l_foot_speed_mean"]], s.features[:, FEATURE_INDEX["r_foot_speed_mean"]])
    assert np.allclose(m.features[:, FEATURE_INDEX["r_foot_speed_mean"]], s.features[:, FEATURE_INDEX["l_foot_speed_mean"]])

    # Lateral displacement & yaw signs flipped after L/R swap
    assert np.allclose(m.features[:, FEATURE_INDEX["l_foot_dright"]], -s.features[:, FEATURE_INDEX["r_foot_dright"]])
    assert np.allclose(m.features[:, FEATURE_INDEX["pelvis_dyaw"]], -s.features[:, FEATURE_INDEX["pelvis_dyaw"]])

    # Foot labels: Left(1) <-> Right(2), None(0) invariant
    expected_foot = np.array([2, 1, 2, 0, 1, 2, 1, 0], dtype=np.int64)
    assert np.array_equal(m.foot_labels, expected_foot)

    # Direction labels: Left(3) <-> Right(4), Forward(1)/Backward(2)/None(0) invariant
    expected_dir = np.array([1, 2, 4, 0, 3, 1, 4, 0], dtype=np.int64)
    assert np.array_equal(m.dir_labels, expected_dir)

    # Category & Step-vs-Neutral invariant
    assert np.array_equal(m.cat_labels, s.cat_labels)

    # Turn & Pivot degrees sign-flipped
    assert np.allclose(m.turn_deg, -s.turn_deg)
    assert np.allclose(m.pivot_deg, -s.pivot_deg)


def test_time_stretch_augmentation_scales_velocities_and_preserves_labels():
    s = _make_dummy_sample()
    stretched = time_stretch_features(s.features, stretch_factor=1.08, phase_shift=0.0, noise_std=0.0)
    assert stretched.shape == s.features.shape
    # Speed channels scale by 1 / 1.08
    assert np.allclose(
        stretched[:, FEATURE_INDEX["l_foot_speed_mean"]],
        s.features[:, FEATURE_INDEX["l_foot_speed_mean"]] / 1.08,
        atol=1e-5,
    )
    # Phase and role channels untouched
    assert np.allclose(stretched[:, FEATURE_INDEX["phase_sin"]], s.features[:, FEATURE_INDEX["phase_sin"]])
    assert np.allclose(stretched[:, FEATURE_INDEX["role_follower"]], s.features[:, FEATURE_INDEX["role_follower"]])

    rng = np.random.default_rng(123)
    ts = time_stretch_sample(s, rng=rng)
    assert ts.is_augmented
    assert np.array_equal(ts.cat_labels, s.cat_labels)
    assert np.array_equal(ts.foot_labels, s.foot_labels)
    assert np.array_equal(ts.dir_labels, s.dir_labels)


def test_augment_training_samples_doubles_and_keeps_video_id():
    samples = [_make_dummy_sample("vid_A", "Leader", 1), _make_dummy_sample("vid_B", "Follower", 2)]
    aug = augment_training_samples(samples, enable_mirror=True, time_stretch_copies=1, seed=42)
    # 2 orig + 2 mirrored = 4 base, + 4 time-stretched = 8 total
    assert len(aug) == 8
    assert {s.video_id for s in aug} == {"vid_A", "vid_B"}


def test_sequence_model_forward_shapes():
    model = BarSequenceClassifier(in_features=NUM_FEATURES)
    x = torch.randn(4, 8, NUM_FEATURES)
    lc, lf, ld, lp = model(x)
    assert lc.shape == (4, 8, 4)
    assert lf.shape == (4, 8, 3)
    assert ld.shape == (4, 8, 5)
    assert lp.shape == (4, 8, len(PIVOTS))


def test_active_learning_merge_and_retrain(tmp_path: Path):
    labels_file = tmp_path / "active_learning_labels.json"
    incoming = [
        {
            "figure": "Crossbody Lead",
            "role": "Leader",
            "bar": 2,
            "count": 5,
            "category": "Turn",
            "foot": "Right",
            "direction": "Forward",
            "turn": 45.0,
            "pivot": 20.0,
        }
    ]
    merged = merge_active_learning_labels(labels_file, incoming)
    assert ("Crossbody Lead", "Leader", 2, 5) in merged

    loaded = load_active_learning_labels(labels_file)
    assert loaded[("Crossbody Lead", "Leader", 2, 5)]["category"] == "Turn"

    # Verify build_labeled_sample applies the correction with elevated weight
    clips = load_manifest(REPO_ROOT / "tools/ml/clips_manifest.json", REPO_ROOT)
    cbl = next(c for c in clips if c.figure_name == "Crossbody Lead")
    windows = extract_clip_windows(cbl)
    w_bar2_leader = next(w for w in windows if w.role == "Leader" and w.bar == 2)
    sample = build_labeled_sample(w_bar2_leader, loaded, human_weight=3.0)
    assert sample.cat_labels[4] == CATEGORY_TO_ID["Turn"]
    assert sample.foot_labels[4] == FOOT_TO_ID["Right"]
    assert sample.dir_labels[4] == DIRECTION_TO_ID["Forward"]
    assert sample.sample_weight[4] == pytest.approx(3.0)

    # End-to-end retrain into tmp_path
    out_pred = tmp_path / "predictions.json"
    report = run_pipeline(
        repo_root=REPO_ROOT,
        labels_path=labels_file,
        predictions_out=out_pred,
        artifacts_dir=tmp_path / "artifacts",
        epochs=20,
        seed=42,
    )
    assert report["activeLearningCorrections"] == 1
    assert out_pred.exists()
    data = json.loads(out_pred.read_text(encoding="utf-8"))
    assert len(data["predictions"]) == report["barsCount"] * 8
    assert data["metrics"]["sequence_model"]["step_vs_neutral_accuracy"] > data["metrics"]["heuristic_baseline"]["step_vs_neutral_accuracy"]


def test_pivot_quantization_and_mirroring_involution():
    assert quantize_pivot_deg(0.0) == PIVOT_TO_ID["0"]
    assert quantize_pivot_deg(15.0) == PIVOT_TO_ID["0"]
    assert quantize_pivot_deg(90.0) == PIVOT_TO_ID["+90"]
    assert quantize_pivot_deg(-90.0) == PIVOT_TO_ID["-90"]
    assert quantize_pivot_deg(180.0) == PIVOT_TO_ID["+180"]
    assert quantize_pivot_deg(-180.0) == PIVOT_TO_ID["-180"]
    assert quantize_pivot_deg(360.0) == PIVOT_TO_ID["+360"]
    assert quantize_pivot_deg(-360.0) == PIVOT_TO_ID["-360"]

    s = _make_dummy_sample(role="Leader")
    m = mirror_sample(s, flip_role=True)
    m2 = mirror_sample(m, flip_role=True)
    assert np.array_equal(m2.pivot_labels, s.pivot_labels)
    # Positive +90 at index 1 (25 deg -> +90) flips to -90
    assert s.pivot_labels[1] == PIVOT_TO_ID["+90"]
    assert m.pivot_labels[1] == PIVOT_TO_ID["-90"]
    # Time stretch preserves pivot labels
    ts = time_stretch_sample(s, rng=np.random.default_rng(77))
    assert np.array_equal(ts.pivot_labels, s.pivot_labels)


def test_unified_footprint_and_pivot_active_learning(tmp_path: Path):
    labels_file = tmp_path / "active_learning_labels.json"
    incoming = [
        {
            "figure": "Spot Turn",
            "role": "Follower",
            "bar": 2,
            "count": 2,
            "source": "footprint",
            "pivot": -180.0,
            "footprintEdit": {
                "dx": 0.0,
                "dz": 0.14,
                "yawDeg": 30.0,
                "pivotDeg": -180.0,
                "contact": "Whole",
            },
        },
        {
            "figure": "Spot Turn",
            "role": "Leader",
            "bar": 1,
            "count": 1,
            "source": "unified",
            "category": "Step",
            "foot": "Left",
            "direction": "Forward",
            "pivot": 90.0,
            "footprintEdit": {
                "dx": -0.02,
                "dz": 0.11,
                "yawDeg": 12.0,
                "pivotDeg": 90.0,
            },
        },
    ]
    merged = merge_active_learning_labels(labels_file, incoming)
    assert ("Spot Turn", "Follower", 2, 2) in merged
    assert merged[("Spot Turn", "Follower", 2, 2)]["footprintEdit"]["pivotDeg"] == -180.0

    loaded = load_active_learning_labels(labels_file)
    clips = load_manifest(REPO_ROOT / "tools/ml/clips_manifest.json", REPO_ROOT)
    st = next(c for c in clips if c.figure_name == "Spot Turn")
    windows = extract_clip_windows(st)
    w_f_b2 = next(w for w in windows if w.role == "Follower" and w.bar == 2)
    sample = build_labeled_sample(w_f_b2, loaded, human_weight=3.0)
    # Count 2 -> index 1: direction derived from dz=+0.14 -> Forward, pivot=-180 -> -180 class, weight=3.0
    assert sample.dir_labels[1] == DIRECTION_TO_ID["Forward"]
    assert sample.pivot_labels[1] == PIVOT_TO_ID["-180"]
    assert sample.pivot_deg[1] == pytest.approx(-180.0)
    assert sample.sample_weight[1] == pytest.approx(3.0)

    out_pred = tmp_path / "predictions.json"
    report = run_pipeline(
        repo_root=REPO_ROOT,
        labels_path=labels_file,
        predictions_out=out_pred,
        artifacts_dir=tmp_path / "artifacts",
        epochs=20,
        seed=42,
    )
    assert report["activeLearningCorrections"] == 2
    assert "pivot_accuracy" in report["metrics"]["sequence_model"]
    data = json.loads(out_pred.read_text(encoding="utf-8"))
    assert all("pivot" in item for item in data["predictions"])
