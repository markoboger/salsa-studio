"""SMPL-X GLB forward kinematics and per-count kinematic feature aggregation.

Aggregates frame-level joint kinematics over each count window [t_c - 0.5*spc, t_c + 0.5*spc]
using the clip's beat calibration (first_count_at, seconds_per_count), producing an (8, F)
feature tensor per 8-count bar for each dancer (Leader / Follower).

Also supports extracting isolated single-frame features at each count instant (no window
aggregation) so experiments can directly measure frame-level vs. per-count aggregation.
"""

from __future__ import annotations

import json
import math
import struct
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Tuple

import numpy as np

# Ordered feature names (F = 36). Layout is strictly L/R symmetric for exact mirroring.
FEATURE_NAMES: Tuple[str, ...] = (
    # 0..7: Left foot
    "l_foot_y_min",
    "l_foot_y_mean",
    "l_foot_speed_mean",
    "l_foot_speed_max",
    "l_foot_dfwd",
    "l_foot_dright",
    "l_foot_dnorm",
    "l_foot_dyaw",
    # 8..15: Right foot
    "r_foot_y_min",
    "r_foot_y_mean",
    "r_foot_speed_mean",
    "r_foot_speed_max",
    "r_foot_dfwd",
    "r_foot_dright",
    "r_foot_dnorm",
    "r_foot_dyaw",
    # 16..20: Left leg angles & relative foot offset
    "l_knee_flex_mean",
    "l_knee_flex_range",
    "l_hip_flex_mean",
    "l_foot_rel_fwd",
    "l_foot_rel_right",
    # 21..25: Right leg angles & relative foot offset
    "r_knee_flex_mean",
    "r_knee_flex_range",
    "r_hip_flex_mean",
    "r_foot_rel_fwd",
    "r_foot_rel_right",
    # 26..32: Pelvis, torso, inter-foot cues
    "pelvis_dfwd",
    "pelvis_dright",
    "pelvis_dyaw",
    "torso_twist",
    "foot_y_diff",
    "foot_speed_diff",
    "stance_sep",
    # 33..35: Rhythmic count phase & role
    "phase_sin",
    "phase_cos",
    "role_follower",
)

NUM_FEATURES = len(FEATURE_NAMES)
FEATURE_INDEX: Dict[str, int] = {name: i for i, name in enumerate(FEATURE_NAMES)}

LOWER_BODY_JOINTS = (
    "Hips",
    "LeftUpLeg",
    "RightUpLeg",
    "Spine",
    "LeftLeg",
    "RightLeg",
    "Spine1",
    "LeftFoot",
    "RightFoot",
    "Spine2",
    "LeftToeBase",
    "RightToeBase",
)

# Parent index within LOWER_BODY_JOINTS (-1 for Hips root)
LOWER_BODY_PARENTS = (-1, 0, 0, 0, 1, 2, 3, 4, 5, 6, 7, 8)


@dataclass
class ClipSpec:
    video_id: str
    figure_name: str
    glb_path: Path
    first_count_at: float
    seconds_per_count: float
    bars: int


@dataclass
class BarWindow:
    video_id: str
    figure_name: str
    role: str  # "Leader" or "Follower"
    bar: int  # 1-based bar index
    features: np.ndarray  # shape (8, NUM_FEATURES), float32
    frame_features: np.ndarray  # shape (8, NUM_FEATURES), float32 (isolated single-frame baseline)
    # Raw geometric cues per count for heuristic baseline & bootstrapping labels
    l_moved: np.ndarray  # shape (8,)
    r_moved: np.ndarray  # shape (8,)
    l_dfwd: np.ndarray  # shape (8,)
    l_dright: np.ndarray  # shape (8,)
    r_dfwd: np.ndarray  # shape (8,)
    r_dright: np.ndarray  # shape (8,)
    l_dyaw_deg: np.ndarray  # shape (8,)
    r_dyaw_deg: np.ndarray  # shape (8,)
    pelvis_dyaw_deg: np.ndarray  # shape (8,)


def _read_glb(path: Path) -> Tuple[dict, bytes]:
    raw = path.read_bytes()
    if raw[:4] != b"glTF":
        raise ValueError(f"Not a valid GLB file: {path}")
    json_len = struct.unpack_from("<I", raw, 12)[0]
    gltf = json.loads(raw[20 : 20 + json_len].decode("utf-8"))
    bin_offset = 20 + json_len
    bin_len = struct.unpack_from("<I", raw, bin_offset)[0]
    bin_data = raw[bin_offset + 8 : bin_offset + 8 + bin_len]
    return gltf, bin_data


def _read_accessor(gltf: dict, bin_data: bytes, acc_idx: int) -> np.ndarray:
    acc = gltf["accessors"][acc_idx]
    bv = gltf["bufferViews"][acc["bufferView"]]
    offset = bv.get("byteOffset", 0) + acc.get("byteOffset", 0)
    count = acc["count"]
    comp_type = acc["componentType"]
    dtype = {5126: np.float32, 5123: np.uint16, 5125: np.uint32, 5120: np.int8, 5121: np.uint8}[comp_type]
    num_comp = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4, "MAT4": 16}[acc["type"]]
    arr = np.frombuffer(bin_data, dtype=dtype, count=count * num_comp, offset=offset)
    if num_comp > 1:
        arr = arr.reshape(count, num_comp)
    return arr.astype(np.float64)


def _quat_mul(a: np.ndarray, b: np.ndarray) -> np.ndarray:
    """Multiply xyzw quaternions, broadcasting over leading dims."""
    ax, ay, az, aw = a[..., 0], a[..., 1], a[..., 2], a[..., 3]
    bx, by, bz, bw = b[..., 0], b[..., 1], b[..., 2], b[..., 3]
    return np.stack(
        [
            aw * bx + ax * bw + ay * bz - az * by,
            aw * by - ax * bz + ay * bw + az * bx,
            aw * bz + ax * by - ay * bx + az * bw,
            aw * bw - ax * bx - ay * by - az * bz,
        ],
        axis=-1,
    )


def _quat_rotate(q: np.ndarray, v: np.ndarray) -> np.ndarray:
    """Rotate 3D vector(s) v by xyzw quaternion(s) q."""
    qvec = q[..., :3]
    qw = q[..., 3:4]
    t = 2.0 * np.cross(qvec, v)
    return v + qw * t + np.cross(qvec, t)


def _wrap_rad(a: np.ndarray) -> np.ndarray:
    return (a + np.pi) % (2.0 * np.pi) - np.pi


def _yaw_from_forward(fwd: np.ndarray) -> np.ndarray:
    return np.arctan2(fwd[..., 0], fwd[..., 2])


def _joint_angle(p_parent: np.ndarray, p_joint: np.ndarray, p_child: np.ndarray) -> np.ndarray:
    """Flexion angle (radians, 0 = straight, >0 = bent) at p_joint."""
    v1 = p_parent - p_joint
    v2 = p_child - p_joint
    n1 = np.linalg.norm(v1, axis=-1, keepdims=True) + 1e-8
    n2 = np.linalg.norm(v2, axis=-1, keepdims=True) + 1e-8
    cos_a = np.clip(np.sum((v1 / n1) * (v2 / n2), axis=-1), -1.0, 1.0)
    return np.pi - np.arccos(cos_a)


def extract_dancer_kinematics(glb_path: Path, role: str) -> Dict[str, np.ndarray]:
    """Run vectorized SMPL-X forward kinematics for Leader or Follower across all frames."""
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
    # Map joint name -> glTF node index for this skin
    joint_node_by_name = {nodes[ni]["name"]: ni for ni in skin["joints"]}
    lb_nodes = [joint_node_by_name[name] for name in LOWER_BODY_JOINTS]
    lb_node_to_local = {ni: idx for idx, ni in enumerate(lb_nodes)}

    # Read timestamps from first sampler
    times = _read_accessor(gltf, bin_data, anim["samplers"][0]["input"])
    num_frames = len(times)

    # Rest local translations & identity rotations
    local_t = np.zeros((num_frames, len(lb_nodes), 3), dtype=np.float64)
    local_r = np.zeros((num_frames, len(lb_nodes), 4), dtype=np.float64)
    local_r[..., 3] = 1.0

    for idx, ni in enumerate(lb_nodes):
        node = nodes[ni]
        if "translation" in node:
            local_t[:, idx, :] = node["translation"]
        if "rotation" in node:
            local_r[:, idx, :] = node["rotation"]

    # Fill animated channels
    for ch in anim["channels"]:
        target_node = ch["target"]["node"]
        if target_node not in lb_node_to_local:
            continue
        idx = lb_node_to_local[target_node]
        sampler = anim["samplers"][ch["sampler"]]
        vals = _read_accessor(gltf, bin_data, sampler["output"])
        path = ch["target"]["path"]
        if path == "translation":
            local_t[:, idx, :] = vals
        elif path == "rotation":
            # Normalize quaternions for numerical stability
            norms = np.linalg.norm(vals, axis=-1, keepdims=True) + 1e-12
            local_r[:, idx, :] = vals / norms

    # Forward kinematics in topological order
    world_pos = np.zeros((num_frames, len(lb_nodes), 3), dtype=np.float64)
    world_rot = np.zeros((num_frames, len(lb_nodes), 4), dtype=np.float64)
    for idx, parent in enumerate(LOWER_BODY_PARENTS):
        if parent < 0:
            world_pos[:, idx, :] = local_t[:, idx, :]
            world_rot[:, idx, :] = local_r[:, idx, :]
        else:
            world_pos[:, idx, :] = world_pos[:, parent, :] + _quat_rotate(world_rot[:, parent, :], local_t[:, idx, :])
            world_rot[:, idx, :] = _quat_mul(world_rot[:, parent, :], local_r[:, idx, :])

    # Compute key kinematic signals
    hips = world_pos[:, 0]
    l_hip, r_hip = world_pos[:, 1], world_pos[:, 2]
    l_knee, r_knee = world_pos[:, 4], world_pos[:, 5]
    l_foot, r_foot = world_pos[:, 7], world_pos[:, 8]
    l_toe, r_toe = world_pos[:, 10], world_pos[:, 11]

    # Floor height normalization (lowest 2nd percentile of toe/foot y)
    floor_y = float(np.percentile(np.minimum(l_toe[:, 1], r_toe[:, 1]), 2.0))
    l_foot_y = np.maximum(0.0, np.minimum(l_foot[:, 1], l_toe[:, 1]) - floor_y)
    r_foot_y = np.maximum(0.0, np.minimum(r_foot[:, 1], r_toe[:, 1]) - floor_y)

    # Foot centers (midpoint of ankle and toe on XZ plane)
    l_xz = 0.5 * (l_foot[:, [0, 2]] + l_toe[:, [0, 2]])
    r_xz = 0.5 * (r_foot[:, [0, 2]] + r_toe[:, [0, 2]])
    hips_xz = hips[:, [0, 2]]

    # Horizontal foot velocities (m/s)
    dt = np.gradient(times)
    dt = np.maximum(dt, 1e-4)
    l_vel = np.linalg.norm(np.gradient(l_xz, axis=0), axis=-1) / dt
    r_vel = np.linalg.norm(np.gradient(r_xz, axis=0), axis=-1) / dt

    # Facing yaws
    fwd_z = np.broadcast_to(np.array([0.0, 0.0, 1.0]), (num_frames, 3))
    hips_yaw = _yaw_from_forward(_quat_rotate(world_rot[:, 0], fwd_z))
    spine2_yaw = _yaw_from_forward(_quat_rotate(world_rot[:, 9], fwd_z))
    l_foot_yaw = np.arctan2(l_toe[:, 0] - l_foot[:, 0], l_toe[:, 2] - l_foot[:, 2])
    r_foot_yaw = np.arctan2(r_toe[:, 0] - r_foot[:, 0], r_toe[:, 2] - r_foot[:, 2])

    # Joint flexion angles
    l_knee_flex = _joint_angle(l_hip, l_knee, l_foot)
    r_knee_flex = _joint_angle(r_hip, r_knee, r_foot)
    l_hip_flex = _joint_angle(world_pos[:, 3], l_hip, l_knee)
    r_hip_flex = _joint_angle(world_pos[:, 3], r_hip, r_knee)

    return {
        "times": times,
        "hips_xz": hips_xz,
        "l_xz": l_xz,
        "r_xz": r_xz,
        "l_foot_y": l_foot_y,
        "r_foot_y": r_foot_y,
        "l_vel": l_vel,
        "r_vel": r_vel,
        "hips_yaw": hips_yaw,
        "spine2_yaw": spine2_yaw,
        "l_foot_yaw": l_foot_yaw,
        "r_foot_yaw": r_foot_yaw,
        "l_knee_flex": l_knee_flex,
        "r_knee_flex": r_knee_flex,
        "l_hip_flex": l_hip_flex,
        "r_hip_flex": r_hip_flex,
    }


def _to_dancer_frame(delta_xz: np.ndarray, yaw: float) -> Tuple[float, float]:
    """Project world XZ displacement into dancer frame: forward=(sin(yaw), cos(yaw)), right=(-cos(yaw), sin(yaw))."""
    fx, fz = math.sin(yaw), math.cos(yaw)
    rx, rz = -fz, fx
    fwd = float(delta_xz[0] * fx + delta_xz[1] * fz)
    right = float(delta_xz[0] * rx + delta_xz[1] * rz)
    return fwd, right


def _interp_vec(times: np.ndarray, arr: np.ndarray, t: float) -> np.ndarray:
    t_clamped = float(np.clip(t, times[0], times[-1]))
    idx = int(np.searchsorted(times, t_clamped, side="right")) - 1
    idx = max(0, min(len(times) - 2, idx))
    alpha = (t_clamped - times[idx]) / max(1e-8, times[idx + 1] - times[idx])
    return arr[idx] * (1.0 - alpha) + arr[idx + 1] * alpha


def _interp_angle(times: np.ndarray, arr: np.ndarray, t: float) -> float:
    t_clamped = float(np.clip(t, times[0], times[-1]))
    idx = int(np.searchsorted(times, t_clamped, side="right")) - 1
    idx = max(0, min(len(times) - 2, idx))
    alpha = (t_clamped - times[idx]) / max(1e-8, times[idx + 1] - times[idx])
    diff = float(_wrap_rad(arr[idx + 1] - arr[idx]))
    return float(_wrap_rad(arr[idx] + alpha * diff))


def _aggregate_bar_features(
    kin: Dict[str, np.ndarray],
    role: str,
    first_count_at: float,
    spc: float,
    bar: int,
    single_frame: bool = False,
) -> Tuple[np.ndarray, Dict[str, np.ndarray]]:
    """Build (8, NUM_FEATURES) array for one 8-count bar (1-based)."""
    times = kin["times"]
    role_val = 1.0 if role == "Follower" else 0.0
    feats = np.zeros((8, NUM_FEATURES), dtype=np.float32)

    l_moved = np.zeros(8, dtype=np.float64)
    r_moved = np.zeros(8, dtype=np.float64)
    l_dfwd_arr = np.zeros(8, dtype=np.float64)
    l_dright_arr = np.zeros(8, dtype=np.float64)
    r_dfwd_arr = np.zeros(8, dtype=np.float64)
    r_dright_arr = np.zeros(8, dtype=np.float64)
    l_dyaw_deg = np.zeros(8, dtype=np.float64)
    r_dyaw_deg = np.zeros(8, dtype=np.float64)
    pelvis_dyaw_deg = np.zeros(8, dtype=np.float64)

    for c in range(8):
        abs_beat = (bar - 1) * 8 + c
        t_c = first_count_at + abs_beat * spc
        t_prev = first_count_at + (abs_beat - 1) * spc

        if single_frame:
            # Isolated single frame closest to t_c (baseline without per-count aggregation)
            fi = int(np.argmin(np.abs(times - t_c)))
            win_idx = np.array([fi])
        else:
            mask = (times >= t_c - 0.5 * spc) & (times <= t_c + 0.5 * spc)
            win_idx = np.where(mask)[0]
            if len(win_idx) == 0:
                win_idx = np.array([int(np.argmin(np.abs(times - t_c)))])

        # Interpolated poses at count instant and previous count instant
        l_curr = _interp_vec(times, kin["l_xz"], t_c)
        r_curr = _interp_vec(times, kin["r_xz"], t_c)
        h_curr = _interp_vec(times, kin["hips_xz"], t_c)
        yaw_curr = _interp_angle(times, kin["hips_yaw"], t_c)
        s2_curr = _interp_angle(times, kin["spine2_yaw"], t_c)
        ly_curr = _interp_angle(times, kin["l_foot_yaw"], t_c)
        ry_curr = _interp_angle(times, kin["r_foot_yaw"], t_c)

        if abs_beat == 0:
            l_prev, r_prev, h_prev = l_curr, r_curr, h_curr
            yaw_prev, ly_prev, ry_prev = yaw_curr, ly_curr, ry_curr
        else:
            l_prev = _interp_vec(times, kin["l_xz"], t_prev)
            r_prev = _interp_vec(times, kin["r_xz"], t_prev)
            h_prev = _interp_vec(times, kin["hips_xz"], t_prev)
            yaw_prev = _interp_angle(times, kin["hips_yaw"], t_prev)
            ly_prev = _interp_angle(times, kin["l_foot_yaw"], t_prev)
            ry_prev = _interp_angle(times, kin["r_foot_yaw"], t_prev)

        # Displacements in previous-count dancer frame
        l_dfwd, l_dright = _to_dancer_frame(l_curr - l_prev, yaw_prev)
        r_dfwd, r_dright = _to_dancer_frame(r_curr - r_prev, yaw_prev)
        p_dfwd, p_dright = _to_dancer_frame(h_curr - h_prev, yaw_prev)
        l_dnorm = float(np.linalg.norm(l_curr - l_prev))
        r_dnorm = float(np.linalg.norm(r_curr - r_prev))

        # Relative foot offset from pelvis at count instant
        l_rel_fwd, l_rel_right = _to_dancer_frame(l_curr - h_curr, yaw_curr)
        r_rel_fwd, r_rel_right = _to_dancer_frame(r_curr - h_curr, yaw_curr)

        # Yaw deltas
        l_dyaw = float(_wrap_rad(ly_curr - ly_prev))
        r_dyaw = float(_wrap_rad(ry_curr - ry_prev))
        p_dyaw = float(_wrap_rad(yaw_curr - yaw_prev))
        twist = float(_wrap_rad(s2_curr - yaw_curr))

        # Window-aggregated stats
        ly_win = kin["l_foot_y"][win_idx]
        ry_win = kin["r_foot_y"][win_idx]
        lv_win = kin["l_vel"][win_idx]
        rv_win = kin["r_vel"][win_idx]
        lk_win = kin["l_knee_flex"][win_idx]
        rk_win = kin["r_knee_flex"][win_idx]
        lh_win = kin["l_hip_flex"][win_idx]
        rh_win = kin["r_hip_flex"][win_idx]

        row = np.array(
            [
                # 0..7 Left foot
                float(np.min(ly_win)),
                float(np.mean(ly_win)),
                float(np.mean(lv_win)),
                float(np.max(lv_win)),
                l_dfwd,
                l_dright,
                l_dnorm,
                l_dyaw,
                # 8..15 Right foot
                float(np.min(ry_win)),
                float(np.mean(ry_win)),
                float(np.mean(rv_win)),
                float(np.max(rv_win)),
                r_dfwd,
                r_dright,
                r_dnorm,
                r_dyaw,
                # 16..20 Left leg
                float(np.mean(lk_win)),
                float(np.max(lk_win) - np.min(lk_win)),
                float(np.mean(lh_win)),
                l_rel_fwd,
                l_rel_right,
                # 21..25 Right leg
                float(np.mean(rk_win)),
                float(np.max(rk_win) - np.min(rk_win)),
                float(np.mean(rh_win)),
                r_rel_fwd,
                r_rel_right,
                # 26..32 Pelvis, torso, inter-foot
                p_dfwd,
                p_dright,
                p_dyaw,
                twist,
                float(np.mean(ly_win) - np.mean(ry_win)),
                float(np.mean(lv_win) - np.mean(rv_win)),
                float(np.linalg.norm(l_curr - r_curr)),
                # 33..35 Phase & role
                math.sin(2.0 * math.pi * c / 8.0),
                math.cos(2.0 * math.pi * c / 8.0),
                role_val,
            ],
            dtype=np.float32,
        )
        feats[c] = row

        l_moved[c] = l_dnorm
        r_moved[c] = r_dnorm
        l_dfwd_arr[c] = l_dfwd
        l_dright_arr[c] = l_dright
        r_dfwd_arr[c] = r_dfwd
        r_dright_arr[c] = r_dright
        l_dyaw_deg[c] = math.degrees(l_dyaw)
        r_dyaw_deg[c] = math.degrees(r_dyaw)
        pelvis_dyaw_deg[c] = math.degrees(p_dyaw)

    cues = {
        "l_moved": l_moved,
        "r_moved": r_moved,
        "l_dfwd": l_dfwd_arr,
        "l_dright": l_dright_arr,
        "r_dfwd": r_dfwd_arr,
        "r_dright": r_dright_arr,
        "l_dyaw_deg": l_dyaw_deg,
        "r_dyaw_deg": r_dyaw_deg,
        "pelvis_dyaw_deg": pelvis_dyaw_deg,
    }
    return feats, cues


def extract_clip_windows(clip: ClipSpec) -> List[BarWindow]:
    """Extract all 8-count bar windows (both Leader and Follower) from a single clip."""
    windows: List[BarWindow] = []
    for role in ("Leader", "Follower"):
        kin = extract_dancer_kinematics(clip.glb_path, role)
        for bar in range(1, clip.bars + 1):
            agg_feats, cues = _aggregate_bar_features(
                kin, role, clip.first_count_at, clip.seconds_per_count, bar, single_frame=False
            )
            frm_feats, _ = _aggregate_bar_features(
                kin, role, clip.first_count_at, clip.seconds_per_count, bar, single_frame=True
            )
            windows.append(
                BarWindow(
                    video_id=clip.video_id,
                    figure_name=clip.figure_name,
                    role=role,
                    bar=bar,
                    features=agg_feats,
                    frame_features=frm_feats,
                    **cues,
                )
            )
    return windows


def load_manifest(manifest_path: Path, repo_root: Path) -> List[ClipSpec]:
    """Load clip specifications from JSON manifest (scales cleanly to 88+ clips)."""
    data = json.loads(manifest_path.read_text(encoding="utf-8"))
    clips: List[ClipSpec] = []
    for entry in data.get("clips", []):
        glb_path = Path(entry["glb_path"])
        if not glb_path.is_absolute():
            glb_path = repo_root / glb_path
        if not glb_path.exists():
            continue
        clips.append(
            ClipSpec(
                video_id=str(entry["video_id"]),
                figure_name=str(entry["figure_name"]),
                glb_path=glb_path,
                first_count_at=float(entry["first_count_at"]),
                seconds_per_count=float(entry["seconds_per_count"]),
                bars=int(entry["bars"]),
            )
        )
    return clips
