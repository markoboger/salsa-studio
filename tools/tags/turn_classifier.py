#!/usr/bin/env python3
"""Motion-based turn detection and classification for Salsa Studio clips.

Reads PromptHMR SMPL-X clothed GLBs for all captured clips (283 YouTube clips + 6 built-in takes),
detects per-dancer (Leader and Follower) turns from body orientation (pelvis + torso yaw) with foot
orientation as supporting evidence, and also runs a foot-only detector for comparison.

Outputs a JSON data file (tools/tags/clip_turns.json and web/public/mocap/clip_turns.json) containing:
  - Per-clip turn events (dancer, start/end seconds, phrase, raw/classified start count, direction,
    degrees, amount class, foot supporting evidence).
  - Per-clip count-1 alignment metadata and doubtfulness flags.
  - Summary statistics and foot-only vs body-orientation comparison metrics.

Usage:
  python3 tools/tags/turn_classifier.py [--out tools/tags/clip_turns.json] [--web-out web/public/mocap/clip_turns.json]
"""
from __future__ import annotations

import argparse
import json
import math
import os
import struct
import time
from collections import Counter, OrderedDict
from typing import Any

import numpy as np
from scipy.ndimage import gaussian_filter1d

# Matches TrainingMocapIndex.DefaultSecondsPerCount in YoutubeTrainingClips.scala
DEFAULT_SECONDS_PER_COUNT = 0.3125
COUNTS_PER_BAR = 8

# Exact calibrated timelines from modules/figures/src/main/scala/salsa/figures/CapturedFigures.scala
BUILT_IN_TAKE_TIMELINES: dict[str, dict[str, Any]] = {
    "take:basic": {
        "asset": "mocap/salsa_basic_prompthmr_smplx_clothed.glb",
        "firstCountAt": 1.161,
        "secondsPerCount": 0.3111,
    },
    "take:crossbody-lead": {
        "asset": "mocap/salsa_crossbody_lead_prompthmr_smplx_clothed.glb",
        "firstCountAt": 1.074,
        "secondsPerCount": 0.3152,
    },
    "take:spot-turn": {
        "asset": "mocap/salsa_spot_turn_prompthmr_smplx_clothed.glb",
        "firstCountAt": 1.069,
        "secondsPerCount": 0.3143,
    },
    "take:she-goes": {
        "asset": "mocap/salsa_she_goes_prompthmr_smplx_clothed.glb",
        "firstCountAt": 1.053,
        "secondsPerCount": 0.2996,
    },
    "take:behind-the-back-spot-turn": {
        "asset": "mocap/salsa_behind_the_back_prompthmr_smplx_clothed.glb",
        "firstCountAt": 1.230,
        "secondsPerCount": 0.2981,
    },
    "take:inside-turn": {
        "asset": "mocap/salsa_inside_turn_prompthmr_smplx_clothed.glb",
        "firstCountAt": 0.981,
        "secondsPerCount": 0.3150,
    },
}

BUILT_IN_DSL_IDS = ["dsl:basicStep", "dsl:koordination", "dsl:cucaracha", "dsl:guapea"]

# Amount classes and English UI labels
AMOUNT_LABELS = {
    "half": "Half Turn",
    "full": "Full Turn",
    "1.5": "1.5 Turns",
    "multiple": "Multiple Turns",
}

DIRECTION_LABELS = {
    "left": "Turn Left",
    "right": "Turn Right",
}

START_COUNT_LABELS = {
    1: "Turn on 1",
    3: "Turn on 3",
    5: "Turn on 5",
    7: "Turn on 7",
}

_GLB_DTYPES = {
    5120: np.int8,
    5121: np.uint8,
    5122: np.int16,
    5123: np.uint16,
    5125: np.uint32,
    5126: np.float32,
}
_GLB_COMPS = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4, "MAT4": 16}

_WANTED_JOINTS = ("Hips", "Spine2", "LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase")


def _qmul(a: np.ndarray, b: np.ndarray) -> np.ndarray:
    ax, ay, az, aw = a[..., 0], a[..., 1], a[..., 2], a[..., 3]
    bx, by, bz, bw = b[..., 0], b[..., 1], b[..., 2], b[..., 3]
    return np.stack([
        aw * bx + ax * bw + ay * bz - az * by,
        aw * by - ax * bz + ay * bw + az * bx,
        aw * bz + ax * by - ay * bx + az * bw,
        aw * bw - ax * bx - ay * by - az * bz,
    ], axis=-1)


def _qrot(q: np.ndarray, v: np.ndarray) -> np.ndarray:
    t = 2.0 * np.cross(q[..., :3], v)
    return v + q[..., 3:4] * t + np.cross(q[..., :3], t)


def read_glb_kinematics(path: str) -> dict[str, dict[str, Any]]:
    """Read world positions and quaternions for key body and foot joints per dancer from a GLB."""
    with open(path, "rb") as f:
        header = f.read(12)
        if len(header) < 12:
            raise ValueError(f"Truncated GLB header: {path}")
        magic, _ver, _length = struct.unpack("<4sII", header)
        if magic != b"glTF":
            raise ValueError(f"Not a GLB file: {path}")
        clen, _ctype = struct.unpack("<I4s", f.read(8))
        j = json.loads(f.read(clen))
        if "EXT_meshopt_compression" in j.get("extensionsUsed", []):
            raise ValueError(f"Meshopt-compressed GLB not supported directly (use uncompressed ORICO GLB): {path}")
        blen, _btype = struct.unpack("<I4s", f.read(8))
        buf = f.read(blen)

    def acc(i: int) -> np.ndarray:
        a = j["accessors"][i]
        bv = j["bufferViews"][a["bufferView"]]
        off = bv.get("byteOffset", 0) + a.get("byteOffset", 0)
        c = _GLB_COMPS[a["type"]]
        arr = np.frombuffer(buf, _GLB_DTYPES[a["componentType"]], a["count"] * c, off).reshape(a["count"], c).astype(np.float64)
        if not np.all(np.isfinite(arr)):
            arr = np.nan_to_num(arr, nan=0.0, posinf=0.0, neginf=0.0)
        return arr

    nodes = j["nodes"]
    parent: dict[int, int] = {}
    for i, n in enumerate(nodes):
        for c in n.get("children", []):
            parent[c] = i

    trans: dict[int, np.ndarray] = {}
    rot: dict[int, np.ndarray] = {}
    times: np.ndarray | None = None
    for a in j.get("animations", []):
        for ch in a["channels"]:
            s = a["samplers"][ch["sampler"]]
            if times is None:
                times = acc(s["input"])[:, 0]
            v = acc(s["output"])
            if ch["target"]["path"] == "translation":
                trans[ch["target"]["node"]] = v
            elif ch["target"]["path"] == "rotation":
                rot[ch["target"]["node"]] = v

    if times is None or len(times) < 4:
        return {}

    N = len(times)
    cache: dict[int, tuple[np.ndarray, np.ndarray]] = {}

    def world(i: int) -> tuple[np.ndarray, np.ndarray]:
        if i in cache:
            return cache[i]
        lt = trans.get(i)
        if lt is None or len(lt) != N:
            lt = np.tile(np.array(nodes[i].get("translation", [0.0, 0.0, 0.0]), float), (N, 1))
        lr = rot.get(i)
        if lr is None or len(lr) != N:
            lr = np.tile(np.array(nodes[i].get("rotation", [0.0, 0.0, 0.0, 1.0]), float), (N, 1))
        if i in parent:
            pt, pr = world(parent[i])
            wt, wr = pt + _qrot(pr, lt), _qmul(pr, lr)
        else:
            wt, wr = lt, lr
        cache[i] = (wt, wr)
        return wt, wr

    out: dict[str, dict[str, Any]] = {}
    for r in j["scenes"][0]["nodes"]:
        role = nodes[r].get("name")
        if role not in ("Leader", "Follower"):
            continue
        joints: dict[str, tuple[np.ndarray, np.ndarray]] = {}
        stack = [r]
        while stack:
            i = stack.pop()
            nm = nodes[i].get("name")
            if nm in _WANTED_JOINTS:
                joints[nm] = world(i)
            stack.extend(nodes[i].get("children", []))
        if "Hips" in joints:
            out[role] = {"times": times, "joints": joints}
    return out


def _unwrap_clean_deg(angles_rad: np.ndarray) -> np.ndarray:
    a = np.asarray(angles_rad, dtype=np.float64)
    finite = np.isfinite(a)
    if not np.any(finite):
        return np.zeros_like(a)
    if not np.all(finite):
        idx = np.arange(len(a))
        a = np.interp(idx, idx[finite], a[finite])
    return np.degrees(np.unwrap(a))


def quat_yaw_deg(q: np.ndarray) -> np.ndarray:
    """Unwrapped yaw in degrees from world quaternion (Y-up, +Z forward, +yaw = left/CCW)."""
    N = len(q)
    z = np.tile([0.0, 0.0, 1.0], (N, 1))
    fwd = _qrot(q, z)
    return _unwrap_clean_deg(np.arctan2(fwd[:, 0], fwd[:, 2]))


def vec_yaw_deg(v: np.ndarray) -> np.ndarray:
    """Unwrapped yaw in degrees from horizontal XZ vector (+yaw = left/CCW)."""
    return _unwrap_clean_deg(np.arctan2(v[:, 0], v[:, 2]))


def extract_yaw_signals(dancer_data: dict[str, Any]) -> dict[str, np.ndarray]:
    """Compute body yaw (pelvis + torso) and foot yaw signals for one dancer."""
    joints = dancer_data["joints"]
    yaw_pelvis = quat_yaw_deg(joints["Hips"][1])
    if "Spine2" in joints:
        yaw_torso = quat_yaw_deg(joints["Spine2"][1])
        # Align torso unwrapped branch to pelvis at frame 0 before blending
        yaw_torso = yaw_torso - round((yaw_torso[0] - yaw_pelvis[0]) / 360.0) * 360.0
        yaw_body = 0.65 * yaw_pelvis + 0.35 * yaw_torso
    else:
        yaw_torso = yaw_pelvis.copy()
        yaw_body = yaw_pelvis.copy()

    # Foot heading from ankle/foot -> toe vector in XZ
    foot_signals = []
    if "LeftFoot" in joints and "LeftToeBase" in joints:
        vl = joints["LeftToeBase"][0] - joints["LeftFoot"][0]
        foot_signals.append(vec_yaw_deg(vl))
    if "RightFoot" in joints and "RightToeBase" in joints:
        vr = joints["RightToeBase"][0] - joints["RightFoot"][0]
        foot_signals.append(vec_yaw_deg(vr))

    if len(foot_signals) == 2:
        lf, rf = foot_signals
        # Align right foot branch to left foot at frame 0
        rf = rf - round((rf[0] - lf[0]) / 360.0) * 360.0
        yaw_feet = 0.5 * (lf + rf)
    elif len(foot_signals) == 1:
        yaw_feet = foot_signals[0]
    else:
        yaw_feet = yaw_pelvis.copy()

    return {
        "body": yaw_body,
        "pelvis": yaw_pelvis,
        "torso": yaw_torso,
        "feet": yaw_feet,
    }


def classify_amount(abs_deg: float) -> str:
    """Classify turn rotation magnitude into half / full / 1.5 / multiple."""
    if abs_deg < 270.0:
        return "half"
    if abs_deg < 450.0:
        return "full"
    if abs_deg < 630.0:
        return "1.5"
    return "multiple"


def classify_start_count(raw_count: float) -> int:
    """Snap a raw 1..9 count value (mod 8) to nearest canonical salsa turn start count in {1, 3, 5, 7}.

    Bins (circular mod 8):
      [8.0, 2.0) -> 1
      [2.0, 4.0) -> 3
      [4.0, 6.0) -> 5
      [6.0, 8.0) -> 7
    """
    c = ((raw_count - 1.0) % 8.0) + 1.0  # in [1.0, 9.0)
    if c < 2.0 or c >= 8.0:
        return 1
    if c < 4.0:
        return 3
    if c < 6.0:
        return 5
    return 7


def youtube_timeline(duration_seconds: float) -> tuple[float, float, int]:
    """Exact count timeline used by Salsa Studio for YouTube clips (toCapturedFigureCoveringClip)."""
    bars = max(1, int(math.ceil(duration_seconds / (COUNTS_PER_BAR * DEFAULT_SECONDS_PER_COUNT) - 1e-9)))
    total_counts = bars * COUNTS_PER_BAR
    spc = duration_seconds / float(total_counts)
    return 0.0, spc, bars


def time_to_phrase_count(t: float, first_count_at: float, seconds_per_count: float, total_bars: int) -> tuple[int, float, float]:
    """Convert clip time (s) to (phrase 1..total_bars, raw_count in [1, 9), beat_index)."""
    beat = (t - first_count_at) / seconds_per_count
    raw_phrase = int(math.floor(beat / COUNTS_PER_BAR)) + 1
    phrase = max(1, min(total_bars, raw_phrase))
    raw_count = (beat % COUNTS_PER_BAR) + 1.0
    return phrase, raw_count, beat


def detect_turns_from_yaw(
    times: np.ndarray,
    yaw: np.ndarray,
    *,
    smooth_sec: float = 0.12,
    omega_active: float = 55.0,
    omega_edge: float = 25.0,
    merge_gap: float = 0.35,
    max_gap_reverse_deg: float = 25.0,
    min_deg: float = 120.0,
    min_duration: float = 0.25,
) -> list[dict[str, Any]]:
    """Segment monotonic turn events from an unwrapped yaw curve (degrees).

    Rule for turn start:
      1. Identify active turning runs where |omega| >= omega_active (55 deg/s) of consistent sign.
      2. Merge consecutive same-sign runs separated by <= merge_gap (0.35 s) with < 25 deg counter-rotation
         (handles momentary spotting / weight-transfer dips in 1.5 and multiple turns).
      3. Expand each turn backward and forward while omega keeps the turn sign and |omega| >= omega_edge (20 deg/s),
         capturing the onset of the turn rotation (including turning preparation) and its completion.
      4. Reject segments with |degrees| < min_deg (120 deg) or duration < min_duration (0.25 s) to exclude
         ordinary salsa sway, Cuban motion, and 90-deg open breaks.
    """
    N = len(times)
    if N < 5:
        return []
    dt = float(np.median(np.diff(times)))
    if dt <= 0:
        return []
    fps = 1.0 / dt
    sigma = max(1.0, smooth_sec * fps)
    ys = gaussian_filter1d(yaw, sigma=sigma)
    omega = np.gradient(ys, dt)

    runs: list[list[int]] = []
    i = 0
    while i < N:
        if abs(omega[i]) >= omega_active:
            sgn = 1 if omega[i] > 0 else -1
            j = i + 1
            while j < N and omega[j] * sgn >= omega_active:
                j += 1
            runs.append([i, j - 1, sgn])
            i = j
        else:
            i += 1

    merged: list[list[int]] = []
    for r in runs:
        if merged and merged[-1][2] == r[2]:
            gap_t = float(times[r[0]] - times[merged[-1][1]])
            if gap_t <= merge_gap:
                gap_y = ys[merged[-1][1]:r[0] + 1]
                if r[2] > 0:
                    rev = float(ys[merged[-1][1]] - gap_y.min())
                else:
                    rev = float(gap_y.max() - ys[merged[-1][1]])
                if rev <= max_gap_reverse_deg:
                    merged[-1][1] = r[1]
                    continue
        merged.append(r)

    # Expand each merged run outward while omega keeps sign and >= omega_edge,
    # stopping at the valley midpoint between adjacent runs so separate turns are never duplicated or glued.
    expanded: list[list[int]] = []
    for idx_r, (s, e, sgn) in enumerate(merged):
        lo_bound = 0
        if idx_r > 0:
            prev_e = merged[idx_r - 1][1]
            if prev_e < s:
                # Valley minimum of |omega| between previous run and this run
                valley = prev_e + int(np.argmin(np.abs(omega[prev_e:s + 1])))
                lo_bound = valley
            else:
                lo_bound = prev_e
        hi_bound = N - 1
        if idx_r + 1 < len(merged):
            next_s = merged[idx_r + 1][0]
            if e < next_s:
                valley = e + int(np.argmin(np.abs(omega[e:next_s + 1])))
                hi_bound = valley
            else:
                hi_bound = next_s
        while s > lo_bound and omega[s - 1] * sgn >= omega_edge:
            s -= 1
        while e < hi_bound and omega[e + 1] * sgn >= omega_edge:
            e += 1
        if expanded and expanded[-1][2] == sgn and s <= expanded[-1][1]:
            # Safety dedupe if two runs still touch
            expanded[-1][1] = max(expanded[-1][1], e)
        else:
            expanded.append([s, e, sgn])

    events: list[dict[str, Any]] = []
    for s, e, sgn in expanded:
        t0 = float(times[s])
        t1 = float(times[e])
        deg = float(ys[e] - ys[s])
        if abs(deg) >= min_deg and (t1 - t0) >= min_duration:
            events.append({
                "startIdx": int(s),
                "endIdx": int(e),
                "startSec": round(t0, 3),
                "endSec": round(t1, 3),
                "direction": "left" if deg > 0 else "right",
                "degrees": round(deg, 1),
                "absDegrees": round(abs(deg), 1),
                "amount": classify_amount(abs(deg)),
                "peakOmega": round(float(np.max(np.abs(omega[s:e + 1]))), 1),
            })
    return events


def assess_count1_alignment(
    kinematics: dict[str, dict[str, Any]],
    first_count_at: float,
    seconds_per_count: float,
    is_calibrated: bool,
) -> dict[str, Any]:
    """Check whether the clip's app count-1 timeline looks aligned with actual dancing motion.

    Flags:
      - intro_stillness: dancers barely move horizontally for > 0.6 s at the start while firstCountAt == 0.
      - uncalibrated_grid: YouTube clip uses the app's default 192 BPM / t=0 grid without per-clip count-1 calibration.
    """
    if is_calibrated:
        return {
            "source": "calibrated",
            "doubtful": False,
            "reasons": [],
            "firstMotionSec": round(first_count_at, 2),
        }

    # Measure when horizontal foot/hip motion begins
    first_motion = None
    for role in ("Leader", "Follower"):
        if role not in kinematics:
            continue
        times = kinematics[role]["times"]
        joints = kinematics[role]["joints"]
        dt = float(np.median(np.diff(times)))
        if dt <= 0:
            continue
        speeds = []
        for k in ("LeftFoot", "RightFoot", "Hips"):
            if k in joints:
                p = joints[k][0][:, [0, 2]]
                v = np.linalg.norm(np.diff(p, axis=0), axis=1) / dt
                v = np.concatenate([[v[0]], v])
                speeds.append(gaussian_filter1d(v, sigma=max(1.0, 0.1 * (1.0 / dt))))
        if speeds:
            max_spd = np.max(speeds, axis=0)
            active = np.where(max_spd >= 0.35)[0]
            if len(active) > 0:
                t_act = float(times[active[0]])
                if first_motion is None or t_act < first_motion:
                    first_motion = t_act

    reasons = ["uncalibrated_grid"]
    if first_motion is not None and first_motion > 0.6:
        reasons.append(f"intro_stillness_{first_motion:.1f}s")

    return {
        "source": "uncalibrated_grid",
        "doubtful": True,
        "hasIntroDelay": bool(first_motion is not None and first_motion > 0.6),
        "reasons": reasons,
        "firstMotionSec": round(first_motion, 2) if first_motion is not None else 0.0,
    }


def analyze_clip(
    clip_id: str,
    glb_path: str,
    first_count_at: float,
    seconds_per_count: float,
    total_bars: int,
    is_calibrated: bool,
) -> dict[str, Any]:
    """Analyze one captured clip: detect body turns, attach foot support, phrase & start count, and foot-only comparison."""
    kin = read_glb_kinematics(glb_path)
    if not kin:
        return {"clipId": clip_id, "skipped": True, "reason": "no_dancer_tracks", "turns": [], "footOnlyTurns": []}

    alignment = assess_count1_alignment(kin, first_count_at, seconds_per_count, is_calibrated)
    turns: list[dict[str, Any]] = []
    foot_only_turns: list[dict[str, Any]] = []

    for role in ("Leader", "Follower"):
        if role not in kin:
            continue
        times = kin[role]["times"]
        sig = extract_yaw_signals(kin[role])
        dt = float(np.median(np.diff(times)))
        fps = 1.0 / dt if dt > 0 else 30.0
        feet_smooth = gaussian_filter1d(sig["feet"], sigma=max(1.0, 0.12 * fps))

        body_evs = detect_turns_from_yaw(times, sig["body"])
        for ev in body_evs:
            s, e = ev["startIdx"], ev["endIdx"]
            f_deg = float(feet_smooth[e] - feet_smooth[s])
            agrees_dir = (f_deg > 0 and ev["degrees"] > 0) or (f_deg < 0 and ev["degrees"] < 0)
            ratio = (f_deg / ev["degrees"]) if abs(ev["degrees"]) > 1e-6 else 0.0
            foot_confirmed = bool(agrees_dir and (abs(f_deg) >= 0.5 * abs(ev["degrees"]) or abs(f_deg) >= 90.0))

            p0, raw_c0, beat0 = time_to_phrase_count(ev["startSec"], first_count_at, seconds_per_count, total_bars)
            p1, raw_c1, beat1 = time_to_phrase_count(ev["endSec"], first_count_at, seconds_per_count, total_bars)
            start_count = classify_start_count(raw_c0)

            # Spans into next phrase substantially? (>= 2.0 counts in endPhrase when endPhrase > startPhrase)
            counts_in_end = max(0.0, beat1 - (p1 - 1) * COUNTS_PER_BAR) if p1 > p0 else 0.0
            spans_phrases = bool(p1 > p0 and counts_in_end >= 2.0)

            turns.append({
                "dancer": role,
                "startSec": ev["startSec"],
                "endSec": ev["endSec"],
                "direction": ev["direction"],
                "degrees": ev["degrees"],
                "amount": ev["amount"],
                "amountLabel": AMOUNT_LABELS[ev["amount"]],
                "directionLabel": DIRECTION_LABELS[ev["direction"]],
                "phrase": p0,
                "endPhrase": p1,
                "spansPhrases": spans_phrases,
                "startCount": start_count,
                "rawStartCount": round(raw_c0, 2),
                "rawEndCount": round(raw_c1, 2),
                "footDegrees": round(f_deg, 1),
                "footAgreesDirection": agrees_dir,
                "footSupportRatio": round(ratio, 2),
                "footConfirmed": foot_confirmed,
            })

        f_evs = detect_turns_from_yaw(times, sig["feet"])
        for fev in f_evs:
            foot_only_turns.append({
                "dancer": role,
                "startSec": fev["startSec"],
                "endSec": fev["endSec"],
                "direction": fev["direction"],
                "degrees": fev["degrees"],
                "amount": fev["amount"],
            })

    turns.sort(key=lambda x: (x["phrase"], x["startSec"], x["dancer"]))
    return {
        "clipId": clip_id,
        "skipped": False,
        "firstCountAt": round(first_count_at, 4),
        "secondsPerCount": round(seconds_per_count, 4),
        "bars": total_bars,
        "alignment": alignment,
        "turns": turns,
        "footOnlyTurns": foot_only_turns,
    }


def compare_body_vs_feet(clips_out: dict[str, dict[str, Any]]) -> dict[str, Any]:
    """Match foot-only turn detections against body-orientation turn detections (temporal IoU >= 0.3)."""
    total_body = 0
    total_foot = 0
    matched_body = 0
    matched_foot = 0
    same_dir = 0
    same_amount = 0
    foot_confirmed_body = 0

    for c in clips_out.values():
        if c.get("skipped"):
            continue
        b_list = c["turns"]
        f_list = c["footOnlyTurns"]
        total_body += len(b_list)
        total_foot += len(f_list)
        foot_confirmed_body += sum(1 for b in b_list if b["footConfirmed"])

        used_f = set()
        for b in b_list:
            best_j = None
            best_iou = 0.0
            for j, f in enumerate(f_list):
                if j in used_f or f["dancer"] != b["dancer"]:
                    continue
                inter = max(0.0, min(b["endSec"], f["endSec"]) - max(b["startSec"], f["startSec"]))
                union = max(b["endSec"], f["endSec"]) - min(b["startSec"], f["startSec"])
                iou = inter / union if union > 0 else 0.0
                if iou >= 0.3 and iou > best_iou:
                    best_iou = iou
                    best_j = j
            if best_j is not None:
                used_f.add(best_j)
                matched_body += 1
                matched_foot += 1
                if f_list[best_j]["direction"] == b["direction"]:
                    same_dir += 1
                if f_list[best_j]["amount"] == b["amount"]:
                    same_amount += 1

    precision = matched_foot / total_foot if total_foot else 0.0
    recall = matched_body / total_body if total_body else 0.0
    f1 = 2 * precision * recall / (precision + recall) if (precision + recall) else 0.0
    return {
        "bodyTurns": total_body,
        "footOnlyTurns": total_foot,
        "matchedTurns": matched_body,
        "footOnlyPrecision": round(precision, 3),
        "footOnlyRecall": round(recall, 3),
        "footOnlyF1": round(f1, 3),
        "matchedDirectionAgreement": round(same_dir / matched_body, 3) if matched_body else 0.0,
        "matchedAmountAgreement": round(same_amount / matched_body, 3) if matched_body else 0.0,
        "bodyTurnsFootConfirmed": foot_confirmed_body,
        "bodyTurnsFootConfirmedRate": round(foot_confirmed_body / total_body, 3) if total_body else 0.0,
    }


DEFAULT_ORICO_GLB_DIR = "/Volumes/ORICO/rgb-mocap-prototype/prompthmr_convert/glb"


def resolve_youtube_glb(web_public: str, asset: str, orico_glb_dir: str = DEFAULT_ORICO_GLB_DIR) -> str:
    rel = asset.replace("mocap/training_prompthmr/", "")
    orico_path = os.path.join(orico_glb_dir, rel)
    if os.path.exists(orico_path):
        return orico_path
    return os.path.join(web_public, asset)


def build_all(repo_root: str, orico_glb_dir: str = DEFAULT_ORICO_GLB_DIR) -> dict[str, Any]:
    web_public = os.path.join(repo_root, "web", "public")
    idx_path = os.path.join(web_public, "mocap", "training_prompthmr", "index.json")
    idx = json.load(open(idx_path, encoding="utf-8"))["clips"]

    clips_out: dict[str, dict[str, Any]] = OrderedDict()
    analyzed = 0
    skipped = 0

    # 1. 283 YouTube clips (uncompressed GLBs on ORICO)
    for cid in sorted(idx.keys()):
        entry = idx[cid]
        glb_path = resolve_youtube_glb(web_public, entry["asset"], orico_glb_dir)
        if not os.path.exists(glb_path):
            clips_out[cid] = {"clipId": cid, "skipped": True, "reason": "missing_glb", "turns": [], "footOnlyTurns": []}
            skipped += 1
            continue
        fc, spc, bars = youtube_timeline(float(entry["durationSeconds"]))
        res = analyze_clip(cid, glb_path, fc, spc, bars, is_calibrated=False)
        clips_out[cid] = res
        if res["skipped"]:
            skipped += 1
        else:
            analyzed += 1

    # 2. 6 built-in takes
    for tid, meta in BUILT_IN_TAKE_TIMELINES.items():
        glb_path = os.path.join(web_public, meta["asset"])
        if not os.path.exists(glb_path):
            clips_out[tid] = {"clipId": tid, "skipped": True, "reason": "missing_glb", "turns": [], "footOnlyTurns": []}
            skipped += 1
            continue
        # Measure duration from GLB to compute barsInClip (matches CaptureBinding.barsInClip)
        kin = read_glb_kinematics(glb_path)
        dur = float(next(iter(kin.values()))["times"][-1]) if kin else 10.0
        fc, spc = meta["firstCountAt"], meta["secondsPerCount"]
        bars = max(1, int(math.floor((dur - fc) / (COUNTS_PER_BAR * spc) + 1e-9)))
        res = analyze_clip(tid, glb_path, fc, spc, bars, is_calibrated=True)
        clips_out[tid] = res
        if res["skipped"]:
            skipped += 1
        else:
            analyzed += 1

    # 3. 4 built-in DSL figures (no capture GLB)
    for did in BUILT_IN_DSL_IDS:
        clips_out[did] = {"clipId": did, "skipped": True, "reason": "synthesized_dsl", "turns": [], "footOnlyTurns": []}
        skipped += 1

    comp = compare_body_vs_feet(clips_out)

    # Distributions
    start_counts_by_dancer = {"Leader": Counter(), "Follower": Counter()}
    dir_counts = Counter()
    amt_counts = Counter()
    clips_with_turns = 0
    intro_delay_clips = 0

    for c in clips_out.values():
        if c.get("skipped"):
            continue
        if c["turns"]:
            clips_with_turns += 1
        if c.get("alignment", {}).get("hasIntroDelay"):
            intro_delay_clips += 1
        for t in c["turns"]:
            start_counts_by_dancer[t["dancer"]][str(t["startCount"])] += 1
            dir_counts[t["direction"]] += 1
            amt_counts[t["amount"]] += 1

    return OrderedDict([
        ("version", 1),
        ("generator", "tools/tags/turn_classifier.py"),
        ("summary", OrderedDict([
            ("totalClips", len(clips_out)),
            ("analyzedClips", analyzed),
            ("skippedClips", skipped),
            ("clipsWithTurns", clips_with_turns),
            ("totalTurns", comp["bodyTurns"]),
            ("byDirection", dict(dir_counts)),
            ("byAmount", dict(amt_counts)),
            ("startCountsByDancer", {
                "Leader": {str(k): start_counts_by_dancer["Leader"].get(str(k), 0) for k in (1, 3, 5, 7)},
                "Follower": {str(k): start_counts_by_dancer["Follower"].get(str(k), 0) for k in (1, 3, 5, 7)},
            }),
            ("uncalibratedClips", sum(1 for c in clips_out.values() if not c.get("skipped") and c["alignment"]["doubtful"])),
            ("introDelayClips", intro_delay_clips),
            ("footOnlyComparison", comp),
        ])),
        ("clips", clips_out),
    ])


def build_web_payload(full: dict[str, Any]) -> dict[str, Any]:
    """Compact payload for web/public/mocap/clip_turns.json (omits footOnlyTurns to keep browser fetch small)."""
    compact_clips = OrderedDict()
    for cid, c in full["clips"].items():
        if c.get("skipped") or not c["turns"]:
            continue
        compact_clips[cid] = {
            "doubtful": bool(c["alignment"]["doubtful"]),
            "turns": [
                {
                    "dancer": t["dancer"],
                    "direction": t["direction"],
                    "amount": t["amount"],
                    "phrase": t["phrase"],
                    "endPhrase": t["endPhrase"],
                    "spansPhrases": t["spansPhrases"],
                    "startCount": t["startCount"],
                    "rawStartCount": t["rawStartCount"],
                    "degrees": t["degrees"],
                    "startSec": t["startSec"],
                    "endSec": t["endSec"],
                }
                for t in c["turns"]
            ],
        }
    return OrderedDict([
        ("version", full["version"]),
        ("clips", compact_clips),
    ])


def main() -> None:
    here = os.path.dirname(os.path.abspath(__file__))
    repo_root = os.path.abspath(os.path.join(here, "..", ".."))
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=os.path.join(here, "clip_turns.json"))
    ap.add_argument("--web-out", default=os.path.join(repo_root, "web", "public", "mocap", "clip_turns.json"))
    args = ap.parse_args()

    t0 = time.time()
    data = build_all(repo_root)
    with open(args.out, "w", encoding="utf-8") as f:
        json.dump(data, f, indent=2, ensure_ascii=False)
        f.write("\n")

    web_data = build_web_payload(data)
    with open(args.web_out, "w", encoding="utf-8") as f:
        json.dump(web_data, f, separators=(",", ":"), ensure_ascii=False)
        f.write("\n")

    elapsed = time.time() - t0
    print(f"Done in {elapsed:.1f}s -> {args.out} & {args.web_out}")
    print(json.dumps(data["summary"], indent=2))


if __name__ == "__main__":
    main()
