"""Data augmentation for 8-count Salsa bar windows (applied strictly to training folds).

1. Mirroring (Left-Right / Leader-Follower symmetry):
   - Swaps all Left <-> Right foot/leg kinematic channels.
   - Negates lateral displacements, yaw deltas, torso twist, and L-R difference channels.
   - Flips Foot labels (Left <-> Right), Direction labels (Left <-> Right; Forward/Backward invariant),
     flips Pivot classes (+90 <-> -90, +180 <-> -180, +360 <-> -360), negates Turn/Pivot degrees,
     and preserves Category (Step/Rock/Pause/Turn) and Step-vs-Neutral.
   - Doubles the effective dataset size.

2. Light time-stretching / temporal jittering:
   - Perturbs temporal speed/phase slightly (stretch factor in [0.92, 1.08], phase jitter +/-0.08 counts),
     interpolating kinematic channels along the 8-count axis and scaling velocities by 1/stretch,
     plus subtle Gaussian sensor jitter.
   - Preserves all discrete labels.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import List, Optional, Tuple

import numpy as np

from .features import FEATURE_INDEX, NUM_FEATURES

# Discrete class vocabularies (shared across dataset, model, and Scala export)
CATEGORIES = ("Pause", "Step", "Rock", "Turn")
CATEGORY_TO_ID = {c: i for i, c in enumerate(CATEGORIES)}

FEET = ("None", "Left", "Right")
FOOT_TO_ID = {f: i for i, f in enumerate(FEET)}

DIRECTIONS = ("None", "Forward", "Backward", "Left", "Right")
DIRECTION_TO_ID = {d: i for i, d in enumerate(DIRECTIONS)}

PIVOTS = ("0", "+90", "-90", "+180", "-180", "+360", "-360")
PIVOT_TO_ID = {p: i for i, p in enumerate(PIVOTS)}
PIVOT_ID_TO_DEG = (0.0, 90.0, -90.0, 180.0, -180.0, 360.0, -360.0)


def quantize_pivot_deg(deg: float) -> int:
    """Quantize a signed pivot angle in degrees (+ CCW, - CW) into PIVOTS class id."""
    a = abs(float(deg))
    if a < 25.0:
        return PIVOT_TO_ID["0"]
    sign = "+" if deg >= 0.0 else "-"
    if a < 135.0:
        return PIVOT_TO_ID[f"{sign}90"]
    if a < 270.0:
        return PIVOT_TO_ID[f"{sign}180"]
    return PIVOT_TO_ID[f"{sign}360"]


# Indices whose values are negated under Left-Right mirroring
_MIRROR_NEGATE_INDICES = tuple(
    FEATURE_INDEX[name]
    for name in (
        "l_foot_dright",
        "l_foot_dyaw",
        "r_foot_dright",
        "r_foot_dyaw",
        "l_foot_rel_right",
        "r_foot_rel_right",
        "pelvis_dright",
        "pelvis_dyaw",
        "torso_twist",
        "foot_y_diff",
        "foot_speed_diff",
    )
)

# Velocity indices scaled inversely with time-stretch factor
_VELOCITY_INDICES = tuple(
    FEATURE_INDEX[name]
    for name in (
        "l_foot_speed_mean",
        "l_foot_speed_max",
        "r_foot_speed_mean",
        "r_foot_speed_max",
        "foot_speed_diff",
    )
)

# Continuous kinematic channels (all except phase_sin, phase_cos, role_follower)
_KINEMATIC_INDICES = tuple(range(0, 33))


@dataclass
class BarSample:
    """One 8-count bar sample with per-count features and multi-task labels."""

    video_id: str
    figure_name: str
    role: str
    bar: int
    features: np.ndarray  # (8, NUM_FEATURES) float32
    cat_labels: np.ndarray  # (8,) int64
    foot_labels: np.ndarray  # (8,) int64
    dir_labels: np.ndarray  # (8,) int64
    turn_deg: np.ndarray  # (8,) float32
    pivot_deg: np.ndarray  # (8,) float32
    sample_weight: np.ndarray  # (8,) float32 (higher for human active-learning corrections)
    pivot_labels: Optional[np.ndarray] = None  # (8,) int64
    is_augmented: bool = False

    def __post_init__(self) -> None:
        if self.pivot_labels is None:
            self.pivot_labels = np.array([quantize_pivot_deg(float(v)) for v in self.pivot_deg], dtype=np.int64)


def mirror_features(features: np.ndarray, flip_role: bool = True) -> np.ndarray:
    """Mirror an (8, F) feature tensor left-to-right. Applying twice is the exact identity."""
    assert features.shape[-1] == NUM_FEATURES
    out = features.copy()
    # Swap Left foot (0..7) <-> Right foot (8..15)
    out[..., 0:8] = features[..., 8:16]
    out[..., 8:16] = features[..., 0:8]
    # Swap Left leg (16..20) <-> Right leg (21..25)
    out[..., 16:21] = features[..., 21:26]
    out[..., 21:26] = features[..., 16:21]
    # Negate signed lateral/yaw/difference features
    for idx in _MIRROR_NEGATE_INDICES:
        out[..., idx] = -out[..., idx]
    # Optionally flip Leader <-> Follower role flag
    if flip_role:
        r_idx = FEATURE_INDEX["role_follower"]
        out[..., r_idx] = 1.0 - out[..., r_idx]
    return out


def mirror_foot_labels(foot_labels: np.ndarray) -> np.ndarray:
    """Flip Left (1) <-> Right (2), keeping None (0) unchanged."""
    out = foot_labels.copy()
    left_mask = foot_labels == FOOT_TO_ID["Left"]
    right_mask = foot_labels == FOOT_TO_ID["Right"]
    out[left_mask] = FOOT_TO_ID["Right"]
    out[right_mask] = FOOT_TO_ID["Left"]
    return out


def mirror_direction_labels(dir_labels: np.ndarray) -> np.ndarray:
    """Flip Left (3) <-> Right (4), keeping None (0), Forward (1), Backward (2) unchanged."""
    out = dir_labels.copy()
    left_mask = dir_labels == DIRECTION_TO_ID["Left"]
    right_mask = dir_labels == DIRECTION_TO_ID["Right"]
    out[left_mask] = DIRECTION_TO_ID["Right"]
    out[right_mask] = DIRECTION_TO_ID["Left"]
    return out


def mirror_pivot_labels(pivot_labels: np.ndarray) -> np.ndarray:
    """Flip signed pivot classes (+90 <-> -90, +180 <-> -180, +360 <-> -360), keeping 0 unchanged."""
    out = pivot_labels.copy()
    for pos, neg in (("+90", "-90"), ("+180", "-180"), ("+360", "-360")):
        p_id, n_id = PIVOT_TO_ID[pos], PIVOT_TO_ID[neg]
        p_mask = pivot_labels == p_id
        n_mask = pivot_labels == n_id
        out[p_mask] = n_id
        out[n_mask] = p_id
    return out


def mirror_sample(sample: BarSample, flip_role: bool = True) -> BarSample:
    """Mirror a BarSample left-to-right with exact feature swaps and label/sign flips."""
    new_role = ("Follower" if sample.role == "Leader" else "Leader") if flip_role else sample.role
    return BarSample(
        video_id=sample.video_id,
        figure_name=sample.figure_name,
        role=new_role,
        bar=sample.bar,
        features=mirror_features(sample.features, flip_role=flip_role),
        cat_labels=sample.cat_labels.copy(),  # Category & Step-vs-Neutral are mirror-invariant
        foot_labels=mirror_foot_labels(sample.foot_labels),
        dir_labels=mirror_direction_labels(sample.dir_labels),
        turn_deg=-sample.turn_deg.copy(),
        pivot_deg=-sample.pivot_deg.copy(),
        sample_weight=sample.sample_weight.copy(),
        pivot_labels=mirror_pivot_labels(sample.pivot_labels),
        is_augmented=True,
    )


def time_stretch_features(
    features: np.ndarray,
    stretch_factor: float = 1.0,
    phase_shift: float = 0.0,
    noise_std: float = 0.0,
    rng: Optional[np.random.Generator] = None,
) -> np.ndarray:
    """Apply light time-stretching and temporal jitter to an (8, F) count window."""
    assert features.shape == (8, NUM_FEATURES)
    t_orig = np.arange(8, dtype=np.float32)
    center = 3.5
    t_src = np.clip((t_orig - center) / stretch_factor + center + phase_shift, 0.0, 7.0)

    out = features.copy()
    for idx in _KINEMATIC_INDICES:
        out[:, idx] = np.interp(t_src, t_orig, features[:, idx]).astype(np.float32)
    vel_scale = np.float32(1.0 / max(0.5, stretch_factor))
    for idx in _VELOCITY_INDICES:
        out[:, idx] *= vel_scale
    if noise_std > 0.0:
        gen = rng if rng is not None else np.random.default_rng(0)
        noise = gen.normal(0.0, noise_std, size=(8, len(_KINEMATIC_INDICES))).astype(np.float32)
        out[:, list(_KINEMATIC_INDICES)] += noise
    return out


def time_stretch_sample(
    sample: BarSample,
    rng: np.random.Generator,
    stretch_range: Tuple[float, float] = (0.92, 1.08),
    max_phase_shift: float = 0.08,
    noise_std: float = 0.015,
) -> BarSample:
    """Produce one lightly time-stretched & jittered copy of a BarSample (labels invariant)."""
    stretch = float(rng.uniform(stretch_range[0], stretch_range[1]))
    shift = float(rng.uniform(-max_phase_shift, max_phase_shift))
    return BarSample(
        video_id=sample.video_id,
        figure_name=sample.figure_name,
        role=sample.role,
        bar=sample.bar,
        features=time_stretch_features(sample.features, stretch, shift, noise_std, rng=rng),
        cat_labels=sample.cat_labels.copy(),
        foot_labels=sample.foot_labels.copy(),
        dir_labels=sample.dir_labels.copy(),
        turn_deg=sample.turn_deg.copy(),
        pivot_deg=sample.pivot_deg.copy(),
        sample_weight=sample.sample_weight.copy(),
        pivot_labels=sample.pivot_labels.copy(),
        is_augmented=True,
    )


def augment_training_samples(
    samples: List[BarSample],
    enable_mirror: bool = True,
    time_stretch_copies: int = 2,
    seed: int = 42,
) -> List[BarSample]:
    """Expand a training fold with mirroring (2x) and light time-stretching.

    IMPORTANT: Only call this on the training split AFTER video_level_kfold/holdout!
    """
    rng = np.random.default_rng(seed)
    base: List[BarSample] = list(samples)
    if enable_mirror:
        base.extend(mirror_sample(s, flip_role=True) for s in samples)
    augmented: List[BarSample] = list(base)
    for _ in range(time_stretch_copies):
        for s in base:
            augmented.append(time_stretch_sample(s, rng=rng))
    return augmented
