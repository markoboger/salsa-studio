"""3D SMPL-X handhold and hand-plane level analysis for Salsa Studio mocap clips.

Extracts per-count:
  - handHold: one of the 7 HandHoldChoice options
      ("LeftRight", "RightLeft", "RightRight", "LeftLeft",
       "BothHands", "CrossHandsRightUp", "CrossHandsLeftUp") or None
  - handLevel: one of the 7 salsa.dsl.HandPlane levels
      ("Hip", "SolarPlexus", "Chest", "ShoulderBlade",
       "NeckShoulder", "Halo", "TopShelf") or None
"""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple

import numpy as np

from tools.ml.features import ClipSpec, _quat_mul, _quat_rotate, _read_accessor, _read_glb

# Exact 7 HandHold values matching salsa.engine.HandHoldChoice.Options
HANDHOLD_CHOICES: Tuple[str, ...] = (
    "LeftRight",
    "RightLeft",
    "RightRight",
    "LeftLeft",
    "BothHands",
    "CrossHandsRightUp",
    "CrossHandsLeftUp",
)

# Exact 7 HandPlane levels matching salsa.dsl.HandPlane (ascending height)
HAND_LEVELS_ASC: Tuple[str, ...] = (
    "Hip",
    "SolarPlexus",
    "Chest",
    "ShoulderBlade",
    "NeckShoulder",
    "Halo",
    "TopShelf",
)

UPPER_BODY_JOINTS: Tuple[str, ...] = (
    "Hips",
    "Spine",
    "Spine1",
    "Spine2",
    "Neck",
    "Head",
    "LeftShoulder",
    "LeftArm",
    "LeftForeArm",
    "LeftHand",
    "RightShoulder",
    "RightArm",
    "RightForeArm",
    "RightHand",
)

# Parent index within UPPER_BODY_JOINTS (-1 for Hips root)
UPPER_BODY_PARENTS: Tuple[int, ...] = (
    -1,  # 0: Hips
    0,   # 1: Spine
    1,   # 2: Spine1
    2,   # 3: Spine2
    3,   # 4: Neck
    4,   # 5: Head
    3,   # 6: LeftShoulder
    6,   # 7: LeftArm
    7,   # 8: LeftForeArm
    8,   # 9: LeftHand
    3,   # 10: RightShoulder
    10,  # 11: RightArm
    11,  # 12: RightForeArm
    12,  # 13: RightHand
)

# Maximum 3D hand-to-hand distance (metres) for a handhold connection in GVHMR/SMPL-X reconstructions.
# SMPL-X LeftHand/RightHand joints sit at the wrist, ~12-16 cm from fingertips, plus mocap jitter.
DEFAULT_CONTACT_THRESHOLD_M: float = 0.42
# Fallback near-contact threshold if dancers have slight mocap separation.
NEAR_CONTACT_THRESHOLD_M: float = 0.55


@dataclass(frozen=True)
class CountHandAnalysis:
    figure: str
    role: str  # "Leader" or "Follower"
    bar: int
    count: int
    hand_hold: Optional[str]
    hand_level: Optional[str]
    hand_hold_changed: bool = False
    min_pair_dist_m: Optional[float] = None


def extract_upper_body_positions(glb_path: Path, role: str) -> Tuple[np.ndarray, Dict[str, np.ndarray]]:
    """Run vectorized SMPL-X upper-body forward kinematics for Leader or Follower."""
    gltf, bin_data = _read_glb(glb_path)
    anim_name = f"{role}Capture"
    anim = next((a for a in gltf.get("animations", []) if a.get("name") == anim_name), None)
    if anim is None:
        raise ValueError(f"Animation {anim_name!r} not found in {glb_path}")

    skin_name = f"{role}Skin"
    skin = next((s for s in gltf.get("skins", []) if s.get("name") == skin_name), None)
    if skin is None:
        skin = gltf["skins"][0 if role == "Leader" else 1]

    nodes = gltf["nodes"]
    joint_node_by_name = {nodes[ni]["name"]: ni for ni in skin["joints"]}
    ub_nodes = [joint_node_by_name[name] for name in UPPER_BODY_JOINTS]
    ub_node_to_local = {ni: idx for idx, ni in enumerate(ub_nodes)}

    times = _read_accessor(gltf, bin_data, anim["samplers"][0]["input"]).reshape(-1)
    num_frames = len(times)

    local_t = np.zeros((num_frames, len(ub_nodes), 3), dtype=np.float64)
    local_r = np.zeros((num_frames, len(ub_nodes), 4), dtype=np.float64)
    local_r[..., 3] = 1.0

    for idx, ni in enumerate(ub_nodes):
        node = nodes[ni]
        if "translation" in node:
            local_t[:, idx, :] = node["translation"]
        if "rotation" in node:
            local_r[:, idx, :] = node["rotation"]

    for ch in anim["channels"]:
        target_node = ch["target"]["node"]
        if target_node not in ub_node_to_local:
            continue
        idx = ub_node_to_local[target_node]
        sampler = anim["samplers"][ch["sampler"]]
        vals = _read_accessor(gltf, bin_data, sampler["output"])
        path = ch["target"]["path"]
        if path == "translation":
            local_t[:, idx, :] = vals
        elif path == "rotation":
            norms = np.linalg.norm(vals, axis=-1, keepdims=True) + 1e-12
            local_r[:, idx, :] = vals / norms

    world_pos = np.zeros_like(local_t)
    world_rot = np.zeros_like(local_r)
    for idx, parent in enumerate(UPPER_BODY_PARENTS):
        if parent == -1:
            world_pos[:, idx, :] = local_t[:, idx, :]
            world_rot[:, idx, :] = local_r[:, idx, :]
        else:
            world_pos[:, idx, :] = world_pos[:, parent, :] + _quat_rotate(
                world_rot[:, parent, :], local_t[:, idx, :]
            )
            world_rot[:, idx, :] = _quat_mul(world_rot[:, parent, :], local_r[:, idx, :])

    pos_by_name = {name: world_pos[:, idx, :] for idx, name in enumerate(UPPER_BODY_JOINTS)}
    return times, pos_by_name


def classify_handhold_from_hands(
    l_left: np.ndarray,
    l_right: np.ndarray,
    f_left: np.ndarray,
    f_right: np.ndarray,
    contact_threshold_m: float = DEFAULT_CONTACT_THRESHOLD_M,
) -> Tuple[Optional[str], float]:
    """Classify one of the 7 HandHoldChoice values from 3D Leader/Follower hand positions.

    Pairs are always Leader hand first, Follower hand second:
      - LR: Leader Left  + Follower Right ("LeftRight")
      - RL: Leader Right + Follower Left  ("RightLeft")
      - RR: Leader Right + Follower Right ("RightRight")
      - LL: Leader Left  + Follower Left  ("LeftLeft")
    """
    d_lr = float(np.linalg.norm(l_left - f_right))
    d_rl = float(np.linalg.norm(l_right - f_left))
    d_rr = float(np.linalg.norm(l_right - f_right))
    d_ll = float(np.linalg.norm(l_left - f_left))
    min_dist = min(d_lr, d_rl, d_rr, d_ll)

    # Check double holds first (BothHands vs CrossHands)
    lr_ok = d_lr <= contact_threshold_m
    rl_ok = d_rl <= contact_threshold_m
    rr_ok = d_rr <= contact_threshold_m
    ll_ok = d_ll <= contact_threshold_m

    open_double = lr_ok and rl_ok
    cross_double = rr_ok and ll_ok

    if open_double and cross_double:
        # Pick whichever double-hold pairing has smaller total distance
        if (d_lr + d_rl) <= (d_rr + d_ll):
            return "BothHands", min_dist
        y_rr = 0.5 * (float(l_right[1]) + float(f_right[1]))
        y_ll = 0.5 * (float(l_left[1]) + float(f_left[1]))
        return ("CrossHandsRightUp" if y_rr >= y_ll else "CrossHandsLeftUp"), min_dist

    if open_double:
        return "BothHands", min_dist
    if cross_double:
        y_rr = 0.5 * (float(l_right[1]) + float(f_right[1]))
        y_ll = 0.5 * (float(l_left[1]) + float(f_left[1]))
        return ("CrossHandsRightUp" if y_rr >= y_ll else "CrossHandsLeftUp"), min_dist

    # Single-hand hold: pick the closest pair within threshold
    candidates = [
        (d_lr, "LeftRight"),
        (d_rl, "RightLeft"),
        (d_rr, "RightRight"),
        (d_ll, "LeftLeft"),
    ]
    best_d, best_name = min(candidates, key=lambda item: item[0])
    if best_d <= max(contact_threshold_m, NEAR_CONTACT_THRESHOLD_M):
        return best_name, min_dist
    return None, min_dist


def classify_hand_level(
    hand_y: float,
    hips_y: float,
    chest_y: float,
    shoulder_y: float,
    head_y: float,
    arm_length: float = 0.55,
) -> str:
    """Map a hand height y (metres) to the nearest of the 7 salsa.dsl.HandPlane levels."""
    solar_y = 0.5 * (hips_y + chest_y)
    shoulder_blade_y = chest_y + 0.65 * (shoulder_y - chest_y)
    halo_y = head_y + 0.14
    top_shelf_y = shoulder_y + max(0.35, arm_length) * 0.85

    anchors = (
        ("Hip", hips_y),
        ("SolarPlexus", solar_y),
        ("Chest", chest_y),
        ("ShoulderBlade", shoulder_blade_y),
        ("NeckShoulder", shoulder_y),
        ("Halo", halo_y),
        ("TopShelf", top_shelf_y),
    )
    return min(anchors, key=lambda item: abs(hand_y - item[1]))[0]


def mark_handhold_changes(handholds: Sequence[Optional[str]]) -> List[bool]:
    """Return a boolean mask marking only beats where the handhold changes (or first appears)."""
    changed: List[bool] = []
    prev: Optional[str] = None
    for h in handholds:
        if h is not None and h != prev:
            changed.append(True)
            prev = h
        else:
            changed.append(False)
    return changed


def _active_hand_y(
    role: str,
    hand_hold: Optional[str],
    left_hand: np.ndarray,
    right_hand: np.ndarray,
) -> float:
    """Height (y) of the connected hand(s) for this dancer, or the higher hand if open/free."""
    ly = float(left_hand[1])
    ry = float(right_hand[1])
    if hand_hold in ("BothHands", "CrossHandsRightUp", "CrossHandsLeftUp"):
        return max(ly, ry)
    if role == "Leader":
        if hand_hold in ("LeftRight", "LeftLeft"):
            return ly
        if hand_hold in ("RightLeft", "RightRight"):
            return ry
    else:
        if hand_hold in ("RightLeft", "LeftLeft"):
            return ly
        if hand_hold in ("LeftRight", "RightRight"):
            return ry
    return max(ly, ry)


def analyze_clip_hands(
    clip: ClipSpec,
    contact_threshold_m: float = DEFAULT_CONTACT_THRESHOLD_M,
) -> Dict[Tuple[str, int, int], CountHandAnalysis]:
    """Analyze per-count HandHold and HandPlane level for both Leader and Follower in a SMPL-X GLB clip."""
    times_l, pos_l = extract_upper_body_positions(clip.glb_path, "Leader")
    times_f, pos_f = extract_upper_body_positions(clip.glb_path, "Follower")

    total_counts = clip.bars * 8
    raw_holds: List[Optional[str]] = []
    raw_dists: List[float] = []
    per_count_pos_l: List[Dict[str, np.ndarray]] = []
    per_count_pos_f: List[Dict[str, np.ndarray]] = []

    half_w = 0.5 * clip.seconds_per_count
    for beat in range(total_counts):
        t_c = clip.first_count_at + beat * clip.seconds_per_count
        mask_l = (times_l >= t_c - half_w) & (times_l <= t_c + half_w)
        mask_f = (times_f >= t_c - half_w) & (times_f <= t_c + half_w)
        if not np.any(mask_l):
            idx = int(np.argmin(np.abs(times_l - t_c)))
            mask_l = np.zeros(len(times_l), dtype=bool)
            mask_l[idx] = True
        if not np.any(mask_f):
            idx = int(np.argmin(np.abs(times_f - t_c)))
            mask_f = np.zeros(len(times_f), dtype=bool)
            mask_f[idx] = True

        med_l = {k: np.median(v[mask_l], axis=0) for k, v in pos_l.items()}
        med_f = {k: np.median(v[mask_f], axis=0) for k, v in pos_f.items()}
        per_count_pos_l.append(med_l)
        per_count_pos_f.append(med_f)

        hold, min_d = classify_handhold_from_hands(
            med_l["LeftHand"],
            med_l["RightHand"],
            med_f["LeftHand"],
            med_f["RightHand"],
            contact_threshold_m=contact_threshold_m,
        )
        raw_holds.append(hold)
        raw_dists.append(min_d)

    changed_mask = mark_handhold_changes(raw_holds)
    out: Dict[Tuple[str, int, int], CountHandAnalysis] = {}

    for role, per_count_pos in (("Leader", per_count_pos_l), ("Follower", per_count_pos_f)):
        for beat in range(total_counts):
            bar = beat // 8 + 1
            count = (beat % 8) + 1
            mp = per_count_pos[beat]
            hold = raw_holds[beat]
            hy = _active_hand_y(role, hold, mp["LeftHand"], mp["RightHand"])
            shoulder_y = 0.5 * (float(mp["LeftShoulder"][1]) + float(mp["RightShoulder"][1]))
            arm_len = float(
                np.linalg.norm(mp["LeftArm"] - mp["LeftForeArm"])
                + np.linalg.norm(mp["LeftForeArm"] - mp["LeftHand"])
            )
            level = classify_hand_level(
                hand_y=hy,
                hips_y=float(mp["Hips"][1]),
                chest_y=float(mp["Spine2"][1]),
                shoulder_y=shoulder_y,
                head_y=float(mp["Head"][1]),
                arm_length=arm_len,
            )
            out[(role, bar, count)] = CountHandAnalysis(
                figure=clip.figure_name,
                role=role,
                bar=bar,
                count=count,
                hand_hold=hold,
                hand_level=level,
                hand_hold_changed=changed_mask[beat],
                min_pair_dist_m=round(raw_dists[beat], 4),
            )
    return out

