"""Active-Learning label store and ground-truth / heuristic baseline builder.

Bridges Marko's manual corrections from BOTH:
  - 3D floor footprint & pivot editing (position offset, yaw, contact, pivotDeg)
  - Leaderboard & Followerboard tables (category, foot, direction, turn, pivot, exception, note)
directly with the 8-count sequence model's training dataset.
"""

from __future__ import annotations

import json
import math
from datetime import datetime, timezone
from pathlib import Path
from typing import Dict, List, Optional, Tuple

import numpy as np

from .augment import (
    CATEGORIES,
    CATEGORY_TO_ID,
    DIRECTIONS,
    DIRECTION_TO_ID,
    FEET,
    FOOT_TO_ID,
    BarSample,
    quantize_pivot_deg,
)
from .features import BarWindow

# Canonical Salsa On1 expected stepping foot by count (1..8)
_LEADER_EXPECTED_FOOT = {
    1: "Left",
    2: "Right",
    3: "Left",
    4: "None",
    5: "Right",
    6: "Left",
    7: "Right",
    8: "None",
}

_FOLLOWER_EXPECTED_FOOT = {
    1: "Right",
    2: "Left",
    3: "Right",
    4: "None",
    5: "Left",
    6: "Right",
    7: "Left",
    8: "None",
}

# Thresholds matching CapturedStepAnalysis / MotionFootprints in Scala
HEURISTIC_STEP_DISTANCE = 0.06
HEURISTIC_MIN_DIR_STEP = 0.09
HEURISTIC_NOISE_DEG = 8.0


def expected_foot_for(role: str, count: int) -> str:
    table = _LEADER_EXPECTED_FOOT if role == "Leader" else _FOLLOWER_EXPECTED_FOOT
    return table[count]


def _direction_from_delta(dfwd: float, dright: float, min_step: float = HEURISTIC_MIN_DIR_STEP) -> str:
    if math.hypot(dfwd, dright) < min_step:
        return "None"
    if abs(dfwd) >= abs(dright):
        return "Forward" if dfwd > 0.0 else "Backward"
    return "Right" if dright > 0.0 else "Left"


def predict_heuristic(window: BarWindow) -> Tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Replicate the existing geometric threshold heuristic (MotionFootprints.StepDistance + CapturedStepAnalysis)."""
    cat_pred = np.zeros(8, dtype=np.int64)
    foot_pred = np.zeros(8, dtype=np.int64)
    dir_pred = np.zeros(8, dtype=np.int64)
    pivot_pred = np.zeros(8, dtype=np.int64)

    for c in range(8):
        count = c + 1
        l_arrives = (c == 0) or (window.l_moved[c] >= HEURISTIC_STEP_DISTANCE)
        r_arrives = (c == 0) or (window.r_moved[c] >= HEURISTIC_STEP_DISTANCE)

        exp = expected_foot_for(window.role, count)
        if l_arrives and r_arrives:
            foot = exp if exp != "None" else ("Left" if window.l_moved[c] >= window.r_moved[c] else "Right")
        elif l_arrives:
            foot = "Left"
        elif r_arrives:
            foot = "Right"
        else:
            foot = "None"

        if foot == "None":
            cat = "Pause"
            direction = "None"
            p_deg = float(window.pelvis_dyaw_deg[c]) if abs(window.pelvis_dyaw_deg[c]) >= HEURISTIC_NOISE_DEG else 0.0
        else:
            moved = window.l_moved[c] if foot == "Left" else window.r_moved[c]
            dyaw = window.l_dyaw_deg[c] if foot == "Left" else window.r_dyaw_deg[c]
            sup_dyaw = window.r_dyaw_deg[c] if foot == "Left" else window.l_dyaw_deg[c]
            dfwd = window.l_dfwd[c] if foot == "Left" else window.r_dfwd[c]
            dright = window.l_dright[c] if foot == "Left" else window.r_dright[c]
            p_deg = float(sup_dyaw) if abs(sup_dyaw) >= HEURISTIC_NOISE_DEG else 0.0
            on_spot_turn = moved < HEURISTIC_MIN_DIR_STEP and abs(dyaw) >= HEURISTIC_NOISE_DEG
            is_rock = (count in (2, 6)) and (foot == exp)
            if on_spot_turn:
                cat = "Turn"
                direction = "None"
            elif is_rock:
                cat = "Rock"
                direction = "None"
            else:
                cat = "Step"
                direction = _direction_from_delta(dfwd, dright)

        cat_pred[c] = CATEGORY_TO_ID[cat]
        foot_pred[c] = FOOT_TO_ID[foot]
        dir_pred[c] = DIRECTION_TO_ID[direction]
        pivot_pred[c] = quantize_pivot_deg(p_deg)

    return cat_pred, foot_pred, dir_pred, pivot_pred


def _normalize_category(raw: Optional[str]) -> Optional[str]:
    if not raw:
        return None
    t = raw.strip().lower()
    if t in ("pause", "neutral", "hold", "tap", "tipp"):
        return "Pause"
    if t == "step":
        return "Step"
    if t == "rock":
        return "Rock"
    if t == "turn":
        return "Turn"
    return None


def _normalize_foot(raw: Optional[str]) -> Optional[str]:
    if raw is None:
        return None
    t = raw.strip().lower()
    if t in ("", "-", "—", "none"):
        return "None"
    if t in ("l", "left"):
        return "Left"
    if t in ("r", "right"):
        return "Right"
    return None


def _normalize_direction(raw: Optional[str]) -> Optional[str]:
    if raw is None:
        return None
    t = raw.strip().lower()
    if t in ("", "-", "—", "none"):
        return "None"
    if t in ("f", "fwd", "forward"):
        return "Forward"
    if t in ("b", "back", "backward"):
        return "Backward"
    if t in ("l", "left"):
        return "Left"
    if t in ("r", "right"):
        return "Right"
    return None


CorrectionKey = Tuple[str, str, int, int]  # (figure_name, role, bar, count)


def load_active_learning_labels(path: Path) -> Dict[CorrectionKey, dict]:
    """Load persisted unified board + footprint/pivot corrections keyed by (figure, role, bar, count)."""
    if not path.exists():
        return {}
    data = json.loads(path.read_text(encoding="utf-8"))
    out: Dict[CorrectionKey, dict] = {}
    for item in data.get("corrections", []):
        key = (
            str(item["figure"]),
            str(item["role"]),
            int(item["bar"]),
            int(item["count"]),
        )
        out[key] = item
    return out


def merge_active_learning_labels(path: Path, incoming_corrections: List[dict]) -> Dict[CorrectionKey, dict]:
    """Merge new board and/or 3D footprint/pivot corrections into the persistent active_learning_labels.json store."""
    merged = load_active_learning_labels(path)
    now = datetime.now(timezone.utc).isoformat()
    for item in incoming_corrections:
        key = (
            str(item["figure"]),
            str(item["role"]),
            int(item["bar"]),
            int(item["count"]),
        )
        rec = dict(merged.get(key, {}))
        for k, v in item.items():
            if k == "footprintEdit" and isinstance(v, dict):
                prev_fp = rec.get("footprintEdit") if isinstance(rec.get("footprintEdit"), dict) else {}
                rec["footprintEdit"] = {**prev_fp, **v}
            else:
                rec[k] = v
        rec["updatedAt"] = now
        merged[key] = rec

    payload = {
        "version": 2,
        "updatedAt": now,
        "count": len(merged),
        "corrections": [merged[k] for k in sorted(merged.keys())],
    }
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return merged


def build_labeled_sample(
    window: BarWindow,
    corrections: Dict[CorrectionKey, dict],
    use_frame_features: bool = False,
    human_weight: float = 3.0,
) -> BarSample:
    """Build a labeled BarSample from structural Salsa On1 ground truth + Marko's board & 3D footprint/pivot edits.

    Any cell corrected by Marko in the Leaderboard/Followerboard or on the 3D floor footprints
    overrides the bootstrap label and receives weight human_weight during training so the
    Active-Learning loop adapts directly.
    """
    cat_labels = np.zeros(8, dtype=np.int64)
    foot_labels = np.zeros(8, dtype=np.int64)
    dir_labels = np.zeros(8, dtype=np.int64)
    pivot_labels = np.zeros(8, dtype=np.int64)
    turn_deg = np.zeros(8, dtype=np.float32)
    pivot_deg = np.zeros(8, dtype=np.float32)
    weights = np.ones(8, dtype=np.float32)

    for c in range(8):
        count = c + 1
        exp_foot = expected_foot_for(window.role, count)

        if exp_foot == "None":
            cat = "Pause"
            foot = "None"
            direction = "None"
            t_deg = 0.0
            p_deg = float(window.pelvis_dyaw_deg[c]) if abs(window.pelvis_dyaw_deg[c]) >= HEURISTIC_NOISE_DEG else 0.0
        else:
            foot = exp_foot
            moved = window.l_moved[c] if foot == "Left" else window.r_moved[c]
            dfwd = window.l_dfwd[c] if foot == "Left" else window.r_dfwd[c]
            dright = window.l_dright[c] if foot == "Left" else window.r_dright[c]
            dyaw = window.l_dyaw_deg[c] if foot == "Left" else window.r_dyaw_deg[c]
            sup_dyaw = window.r_dyaw_deg[c] if foot == "Left" else window.l_dyaw_deg[c]

            t_deg = float(dyaw) if abs(dyaw) >= HEURISTIC_NOISE_DEG else 0.0
            p_deg = float(sup_dyaw) if abs(sup_dyaw) >= HEURISTIC_NOISE_DEG else 0.0

            if moved < HEURISTIC_MIN_DIR_STEP and abs(dyaw) >= 35.0:
                cat = "Turn"
                direction = "None"
            elif count in (2, 6):
                cat = "Rock"
                direction = "None"
            else:
                cat = "Step"
                direction = _direction_from_delta(dfwd, dright, min_step=0.05)

        # Apply human active-learning override (board table and/or 3D footprint/pivot edit)
        corr = corrections.get((window.figure_name, window.role, window.bar, count))
        if corr is not None:
            fp_edit = corr.get("footprintEdit") if isinstance(corr.get("footprintEdit"), dict) else None
            if fp_edit is not None:
                # 3D footprint edit cues (used unless overridden by explicit board fields)
                contact = str(fp_edit.get("contact") or "").strip().lower()
                if contact in ("ball", "toe") and "category" not in corr:
                    cat = "Pause"
                if fp_edit.get("pivotDeg") is not None and corr.get("pivot") is None:
                    p_deg = float(fp_edit["pivotDeg"])
                if fp_edit.get("yawDeg") is not None and corr.get("turn") is None:
                    t_deg = float(fp_edit["yawDeg"])
                dx = float(fp_edit.get("dx") or 0.0)
                dz = float(fp_edit.get("dz") or 0.0)
                if "direction" not in corr and math.hypot(dx, dz) >= HEURISTIC_STEP_DISTANCE:
                    # dancer-local: +z forward, +x left (so dright = -dx)
                    direction = _direction_from_delta(dz, -dx, min_step=HEURISTIC_STEP_DISTANCE)

            c_ov = _normalize_category(corr.get("category"))
            f_ov = _normalize_foot(corr.get("foot"))
            d_ov = _normalize_direction(corr.get("direction"))
            if c_ov is not None:
                cat = c_ov
            if f_ov is not None:
                foot = f_ov
            if d_ov is not None:
                direction = d_ov
            if corr.get("turn") is not None:
                t_deg = float(corr["turn"])
            if corr.get("pivot") is not None:
                p_deg = float(corr["pivot"])
            weights[c] = human_weight

        cat_labels[c] = CATEGORY_TO_ID[cat]
        foot_labels[c] = FOOT_TO_ID[foot]
        dir_labels[c] = DIRECTION_TO_ID[direction]
        pivot_labels[c] = quantize_pivot_deg(p_deg)
        turn_deg[c] = t_deg
        pivot_deg[c] = p_deg

    feats = window.frame_features if use_frame_features else window.features
    return BarSample(
        video_id=window.video_id,
        figure_name=window.figure_name,
        role=window.role,
        bar=window.bar,
        features=feats.astype(np.float32),
        cat_labels=cat_labels,
        foot_labels=foot_labels,
        dir_labels=dir_labels,
        turn_deg=turn_deg,
        pivot_deg=pivot_deg,
        sample_weight=weights,
        pivot_labels=pivot_labels,
        is_augmented=False,
    )
