"""Temporal foot smoothing and analytical two-bone Foot-IK for PromptHMR SMPL-X captures.

Used by convert_prompthmr_to_salsa_glb.py when --foot-smooth is given (off by default, so the existing
conversion stays bit-identical). Works on the converter's own representation of one dancer:

  local  (N, 55, 3, 3)  local joint rotations (SMPL-X order)
  pelvis (N, 3)         pelvis positions in the export world (Y up, floor y = 0)
  Jr     (55, 3)        rest joint positions of the shaped body

Pipeline per dancer:
  1. One-Euro filter (Casiez et al. 2012) on the pelvis (gentle, vertical only by default) and on the
     local rotations of hips, knees, ankles and feet (rotation vectors). The cutoff rises with speed, so
     planted feet become steady while fast kicks and turns stay crisp.
  2. Per-foot sole height from the skinned foot vertices (ankle + foot + toe weights), stance detection
     from sole height relative to that foot's own low percentile and horizontal sole speed, with
     hysteresis and a raised-cosine fade of ~4 frames at both ends of every contact.
  3. Stance targets: sole on y = 0 and the horizontal sole position locked to the contact's anchor
     (median of the contact), blended by the contact weight. Feet below the floor outside stance are
     lifted out of it.
  4. If a stance target is below what the nearly straight leg can reach, the pelvis is lowered by the
     missing amount (smoothed over time, limited), then both legs are solved again.
  5. Exact analytical two-bone IK (hip -> knee -> ankle, law of cosines) in the plane spanned by the
     hip-ankle axis and the current knee pole, so the knee keeps bending the way it did. Reach is clamped
     to [max(min reach, 0.30), 0.995] * (L1 + L2). The ankle keeps its world orientation, so the sole
     keeps its natural pitch (heel lift / toe rise) and add_dance_heels.py still measures the heels.

Everything is deterministic and free of NaNs: degenerate directions fall back to the previous frame.
"""
from __future__ import annotations

import math
from dataclasses import dataclass, field

import numpy as np

PELVIS = 0
LEGS = {
    "Left": {"hip": 1, "knee": 4, "ankle": 7, "foot": 10},
    "Right": {"hip": 2, "knee": 5, "ankle": 8, "foot": 11},
}
LEG_JOINTS = [1, 2, 4, 5, 7, 8, 10, 11]
MAX_EXTENSION = 0.995
MIN_EXTENSION = 0.30


@dataclass
class FootSmoothSettings:
    fps: float = 25.0
    # One-Euro parameters (cutoff Hz, speed coefficient)
    pelvis_min_cutoff: float = 1.2
    pelvis_beta: float = 0.4
    pelvis_axes: tuple = (1,)            # smooth only the vertical pelvis motion by default
    leg_min_cutoff: float = 1.5
    leg_beta: float = 0.6
    d_cutoff: float = 1.0
    # stance detection
    stance_height_margin: float = 0.012  # m above the dancer's low sole level (10th pct of the lower foot) to enter
    stance_height_hyst: float = 0.008    # extra margin to stay in stance
    stance_speed: float = 0.60           # m/s horizontal sole speed to enter stance
    stance_speed_hyst: float = 0.30      # extra speed to stay in stance
    stance_percentile: float = 10.0
    min_contact_frames: int = 3
    fade_frames: int = 4
    # corrections
    lock_horizontal: float = 0.85        # fraction of the horizontal drift toward the contact anchor removed
    max_lock_shift: float = 0.025        # m, largest horizontal correction applied to a stance ankle
    ground_stance: float = 1.0           # fraction of the stance sole height error corrected
    lift_penetration: float = 1.0        # fraction of below-floor depth corrected outside stance
    max_pelvis_drop: float = 0.06        # m
    pelvis_drop_smooth_frames: float = 3.0
    extra: dict = field(default_factory=dict)


# ------------------------------------------------------------------ One-Euro ---------------------------------------
def _alpha(cutoff, dt):
    tau = 1.0 / (2.0 * math.pi * np.maximum(cutoff, 1e-6))
    return 1.0 / (1.0 + tau / dt)


def one_euro(x, fps, min_cutoff=1.0, beta=0.0, d_cutoff=1.0):
    """One-Euro filter on a signal (N,) or (N, D). Adaptive cutoff = min_cutoff + beta * |dx/dt|."""
    x = np.asarray(x, dtype=float)
    if len(x) < 2:
        return x.copy()
    dt = 1.0 / float(fps)
    out = np.empty_like(x)
    out[0] = x[0]
    dx_hat = np.zeros_like(x[0])
    a_d = _alpha(d_cutoff, dt)
    for i in range(1, len(x)):
        dx = (x[i] - out[i - 1]) / dt
        dx_hat = a_d * dx + (1.0 - a_d) * dx_hat
        cutoff = min_cutoff + beta * np.abs(dx_hat)
        a = _alpha(cutoff, dt)
        out[i] = a * x[i] + (1.0 - a) * out[i - 1]
    return out


def _mat_to_rotvec(R):
    R = np.asarray(R, dtype=float)
    tr = np.clip((np.trace(R) - 1.0) / 2.0, -1.0, 1.0)
    ang = math.acos(tr)
    v = np.array([R[2, 1] - R[1, 2], R[0, 2] - R[2, 0], R[1, 0] - R[0, 1]])
    s = np.linalg.norm(v)
    if ang < 1e-8:
        return 0.5 * v
    if math.pi - ang < 1e-5:
        # near 180 degrees: axis from the symmetric part
        A = (R + np.eye(3)) / 2.0
        k = int(np.argmax(np.diag(A)))
        axis = A[:, k] / math.sqrt(max(A[k, k], 1e-12))
        if np.dot(axis, v) < 0:
            axis = -axis
        return axis / max(np.linalg.norm(axis), 1e-12) * ang
    return v / s * ang


def _rotvec_to_mat(r):
    r = np.asarray(r, dtype=float)
    th = float(np.linalg.norm(r))
    if th < 1e-12:
        return np.eye(3)
    k = r / th
    K = np.array([[0, -k[2], k[1]], [k[2], 0, -k[0]], [-k[1], k[0], 0]])
    return np.eye(3) + math.sin(th) * K + (1 - math.cos(th)) * (K @ K)


def _mats_to_quats(R):
    """Rotation matrices (N, 3, 3) -> quaternions (N, 4) as x, y, z, w (Shepperd's method)."""
    R = np.asarray(R, dtype=float)
    q = np.zeros((len(R), 4))
    for i, m in enumerate(R):
        t = np.trace(m)
        if t > 0:
            s = math.sqrt(t + 1.0) * 2
            q[i] = [(m[2, 1] - m[1, 2]) / s, (m[0, 2] - m[2, 0]) / s, (m[1, 0] - m[0, 1]) / s, s / 4]
        elif m[0, 0] > m[1, 1] and m[0, 0] > m[2, 2]:
            s = math.sqrt(1.0 + m[0, 0] - m[1, 1] - m[2, 2]) * 2
            q[i] = [s / 4, (m[0, 1] + m[1, 0]) / s, (m[0, 2] + m[2, 0]) / s, (m[2, 1] - m[1, 2]) / s]
        elif m[1, 1] > m[2, 2]:
            s = math.sqrt(1.0 + m[1, 1] - m[0, 0] - m[2, 2]) * 2
            q[i] = [(m[0, 1] + m[1, 0]) / s, s / 4, (m[1, 2] + m[2, 1]) / s, (m[0, 2] - m[2, 0]) / s]
        else:
            s = math.sqrt(1.0 + m[2, 2] - m[0, 0] - m[1, 1]) * 2
            q[i] = [(m[0, 2] + m[2, 0]) / s, (m[1, 2] + m[2, 1]) / s, s / 4, (m[1, 0] - m[0, 1]) / s]
    return q / np.linalg.norm(q, axis=1, keepdims=True)


def _quat_to_mat(q):
    x, y, z, w = q / max(np.linalg.norm(q), 1e-12)
    return np.array([
        [1 - 2 * (y * y + z * z), 2 * (x * y - z * w), 2 * (x * z + y * w)],
        [2 * (x * y + z * w), 1 - 2 * (x * x + z * z), 2 * (y * z - x * w)],
        [2 * (x * z - y * w), 2 * (y * z + x * w), 1 - 2 * (x * x + y * y)],
    ])


def smooth_rotations(R, fps, min_cutoff=1.5, beta=0.6, d_cutoff=1.0):
    """One-Euro filter on a sequence of rotation matrices (N, 3, 3).

    The rotations are turned into sign-continuous quaternions, each component is filtered, and the result is
    renormalised. Frame-to-frame rotations are small, so the filtered quaternion stays close to the rotation
    manifold and renormalisation is harmless.
    """
    R = np.asarray(R, dtype=float)
    if len(R) < 2:
        return R.copy()
    q = _mats_to_quats(R)
    for i in range(1, len(q)):
        if np.dot(q[i], q[i - 1]) < 0:
            q[i] = -q[i]
    qs = one_euro(q, fps, min_cutoff, beta, d_cutoff)
    return np.stack([_quat_to_mat(x) for x in qs])


# ------------------------------------------------------------------ rotations --------------------------------------
def rotation_between(a, b):
    """Shortest rotation taking unit vector a to unit vector b."""
    a = np.asarray(a, float); b = np.asarray(b, float)
    a = a / max(np.linalg.norm(a), 1e-12); b = b / max(np.linalg.norm(b), 1e-12)
    v = np.cross(a, b)
    c = float(np.clip(np.dot(a, b), -1.0, 1.0))
    s = float(np.linalg.norm(v))
    if s < 1e-10:
        if c > 0:
            return np.eye(3)
        # opposite: rotate 180 degrees about any axis perpendicular to a
        helper = np.array([1.0, 0.0, 0.0]) if abs(a[0]) < 0.9 else np.array([0.0, 1.0, 0.0])
        axis = np.cross(a, helper); axis /= np.linalg.norm(axis)
        return _rotvec_to_mat(axis * math.pi)
    return _rotvec_to_mat(v / s * math.atan2(s, c))


# ------------------------------------------------------------------ two-bone IK ------------------------------------
def solve_two_bone(hip, knee, ankle, target, pole_hint=None, max_extension=MAX_EXTENSION,
                   min_extension=MIN_EXTENSION):
    """Analytical two-bone IK. Returns (new_knee, reached_target, clamped_distance).

    The knee stays in the plane spanned by the hip->target axis and the current knee pole (the component of
    knee - hip perpendicular to hip->ankle), so the bend direction is preserved and the knee never flips.
    """
    hip = np.asarray(hip, float); knee = np.asarray(knee, float)
    ankle = np.asarray(ankle, float); target = np.asarray(target, float)
    L1 = float(np.linalg.norm(knee - hip)); L2 = float(np.linalg.norm(ankle - knee))
    if L1 < 1e-9 or L2 < 1e-9:
        return knee.copy(), ankle.copy(), 0.0
    to_t = target - hip
    d = float(np.linalg.norm(to_t))
    if d < 1e-9:
        u = ankle - hip
        d0 = float(np.linalg.norm(u))
        u = u / d0 if d0 > 1e-9 else np.array([0.0, -1.0, 0.0])
        d = 1e-9
    else:
        u = to_t / d
    lo = max(abs(L1 - L2) + 1e-4, min_extension * (L1 + L2))
    hi = max_extension * (L1 + L2)
    dc = float(np.clip(d, lo, hi))
    # pole: knee offset perpendicular to the current hip->ankle axis
    axis = ankle - hip
    na = float(np.linalg.norm(axis))
    axis = axis / na if na > 1e-9 else u
    pole = (knee - hip) - np.dot(knee - hip, axis) * axis
    if np.linalg.norm(pole) < 1e-6 and pole_hint is not None:
        pole = np.asarray(pole_hint, float) - np.dot(pole_hint, axis) * axis
    # re-project perpendicular to the new axis
    pole = pole - np.dot(pole, u) * u
    if np.linalg.norm(pole) < 1e-8:
        helper = np.array([0.0, 0.0, 1.0]) if abs(u[2]) < 0.9 else np.array([1.0, 0.0, 0.0])
        pole = helper - np.dot(helper, u) * u
    pole = pole / np.linalg.norm(pole)
    cos_a = (L1 * L1 + dc * dc - L2 * L2) / (2.0 * L1 * dc)
    cos_a = float(np.clip(cos_a, -1.0, 1.0))
    sin_a = math.sqrt(max(0.0, 1.0 - cos_a * cos_a))
    new_knee = hip + L1 * (cos_a * u + sin_a * pole)
    reached = hip + dc * u
    return new_knee, reached, dc


# ------------------------------------------------------------------ contact ----------------------------------------
def _runs(mask):
    runs = []
    start = None
    for i, m in enumerate(mask):
        if m and start is None:
            start = i
        elif not m and start is not None:
            runs.append((start, i)); start = None
    if start is not None:
        runs.append((start, len(mask)))
    return runs


def detect_stance(sole_y, sole_xz, fps, s: FootSmoothSettings, other_sole_y=None, floor_y=0.0):
    """Boolean stance mask with hysteresis, short contacts removed, gaps of one frame closed.

    A foot is in stance while its sole is close to the dancer's low sole level (steps in place barely move
    horizontally, so height is the main cue) and, when the other foot is given, not clearly above the other
    foot. Horizontal speed only rejects fast sliding / swinging feet.
    """
    N = len(sole_y)
    speed = np.zeros(N)
    if N > 1:
        speed[1:] = np.linalg.norm(np.diff(sole_xz, axis=0), axis=1) * fps
        speed[0] = speed[1]
    both = sole_y if other_sole_y is None else np.minimum(sole_y, other_sole_y)
    base = max(float(np.percentile(both, s.stance_percentile)), floor_y)
    h_in = base + s.stance_height_margin
    h_out = h_in + s.stance_height_hyst
    v_in = s.stance_speed
    v_out = s.stance_speed + s.stance_speed_hyst
    mask = np.zeros(N, dtype=bool)
    on = False
    for i in range(N):
        rel_in = other_sole_y is None or sole_y[i] <= other_sole_y[i] + s.stance_height_margin
        rel_out = other_sole_y is None or sole_y[i] <= other_sole_y[i] + s.stance_height_margin + s.stance_height_hyst
        if on:
            on = bool(sole_y[i] < h_out and speed[i] < v_out and rel_out)
        else:
            on = bool(sole_y[i] < h_in and speed[i] < v_in and rel_in)
        mask[i] = on
    for a, b in _runs(~mask):
        if a > 0 and b < N and b - a <= 1:
            mask[a:b] = True
    for a, b in _runs(mask):
        if b - a < s.min_contact_frames:
            mask[a:b] = False
    return mask, speed


def contact_weights(mask, fade_frames=4):
    """1 inside every contact, fading to 0 with a raised cosine over fade_frames outside each contact.

    The fade lies outside the detected contact so the planted part of the stance is fully corrected, and the
    weight is continuous everywhere (no knee pops at touch-down or lift-off).
    """
    mask = np.asarray(mask, dtype=bool)
    N = len(mask)
    w = mask.astype(float)
    f = max(int(fade_frames), 0)
    if f == 0 or N == 0:
        return w
    for a, b in _runs(mask):
        for k in range(1, f + 1):
            val = 0.5 + 0.5 * math.cos(math.pi * k / (f + 1))   # k=1 -> close to 1, k=f -> close to 0
            if a - k >= 0 and not mask[a - k]:
                w[a - k] = max(w[a - k], val)
            if b - 1 + k < N and not mask[b - 1 + k]:
                w[b - 1 + k] = max(w[b - 1 + k], val)
    return np.clip(w, 0.0, 1.0)


def _smooth_signal(x, sigma_frames):
    if sigma_frames <= 0 or len(x) < 3:
        return x
    r = int(math.ceil(3 * sigma_frames))
    t = np.arange(-r, r + 1)
    k = np.exp(-0.5 * (t / sigma_frames) ** 2); k /= k.sum()
    xp = np.pad(x, r, mode="edge")
    return np.convolve(xp, k, mode="valid")


# ------------------------------------------------------------------ soles ------------------------------------------
def foot_vertex_weights(weights, joints):
    """Per-vertex skin weight on the given joints (top-4 like the exporter)."""
    top = np.argsort(-weights, axis=1)[:, :4]
    tw = np.take_along_axis(weights, top, 1)
    tw = np.clip(tw, 0, None); tw /= np.maximum(tw.sum(1, keepdims=True), 1e-12)
    sel = np.isin(top, joints)
    return top, tw, np.sum(tw * sel, axis=1)


def skin_vertices(idx, v, Jr, top, tw, G, P, frames=None):
    """Skinned positions (N, len(idx), 3) of vertices idx."""
    N = G.shape[0] if frames is None else len(frames)
    fr = np.arange(G.shape[0]) if frames is None else np.asarray(frames)
    out = np.zeros((N, len(idx), 3))
    for k in range(4):
        jj = top[idx, k]
        rel = v[idx] - Jr[jj]
        out += tw[idx, k][None, :, None] * (np.einsum("fvij,vj->fvi", G[fr][:, jj], rel) + P[fr][:, jj])
    return out


# ------------------------------------------------------------------ main -------------------------------------------
def smooth_dancer(model, local, pelvis, v, Jr, fps, settings: FootSmoothSettings | None = None):
    """Smooth one dancer. Returns (local_new, pelvis_new, report)."""
    s = settings or FootSmoothSettings(fps=fps)
    local = np.array(local, dtype=float, copy=True)
    pelvis = np.array(pelvis, dtype=float, copy=True)
    N = len(local)
    report = {"frames": int(N)}
    if N < 3:
        return local, pelvis, report

    # 1. temporal smoothing
    for ax in s.pelvis_axes:
        pelvis[:, ax] = one_euro(pelvis[:, ax], fps, s.pelvis_min_cutoff, s.pelvis_beta, s.d_cutoff)
    for j in LEG_JOINTS:
        local[:, j] = smooth_rotations(local[:, j], fps, s.leg_min_cutoff, s.leg_beta, s.d_cutoff)

    weights = model.weights
    feet = {}
    for side, J in LEGS.items():
        top, tw, wv = foot_vertex_weights(weights, [J["ankle"], J["foot"], J["foot"] + 0])
        # toe joint: left toe = 10, right toe = 11 -> SMPL-X left_foot=10? use names via children
        feet[side] = (top, tw)
    # children of ankles are the foot joints (10, 11); children of feet are toes (not always present in 55? yes 10,11 are feet)
    # SMPL-X: 7 ankle L, 8 ankle R, 10 foot L, 11 foot R. Toes are not separate joints beyond 10/11 in body; 10/11 are the feet.
    idx_side = {}
    for side, J in LEGS.items():
        top, tw, wv = foot_vertex_weights(weights, [J["ankle"], J["foot"]])
        idx_side[side] = (np.where(wv > 0.5)[0], top, tw)

    def fk():
        return model.fk(local, Jr, pelvis)

    G, P = fk()

    def sole_stats(side):
        idx, top, tw = idx_side[side]
        pts = skin_vertices(idx, v, Jr, top, tw, G, P)
        k = np.argmin(pts[:, :, 1], axis=1)
        sole_y = pts[np.arange(N), k, 1]
        # horizontal reference: mean of the lowest 5% vertices (stable contact patch)
        order = np.argsort(pts[:, :, 1], axis=1)[:, : max(3, len(idx) // 20)]
        low = np.take_along_axis(pts, order[:, :, None], axis=1)
        sole_xz = low[:, :, [0, 2]].mean(axis=1)
        return sole_y, sole_xz, pts

    targets = {}
    weights_c = {}
    soles = {side: sole_stats(side) for side in LEGS}
    for side in LEGS:
        sole_y, sole_xz, pts = soles[side]
        other = soles["Right" if side == "Left" else "Left"][0]
        mask, speed = detect_stance(sole_y, sole_xz, fps, s, other)
        w = contact_weights(mask, s.fade_frames)
        weights_c[side] = w
        ankle = P[:, LEGS[side]["ankle"]]
        tgt = ankle.copy()
        # vertical: stance sole -> 0
        tgt[:, 1] += -s.ground_stance * w * sole_y
        # penetration outside stance
        pen = np.minimum(sole_y, 0.0)
        tgt[:, 1] += -s.lift_penetration * (1.0 - w) * pen
        # horizontal lock: during a contact the ankle keeps its horizontal offset from the sole patch it had
        # at mid-stance, so the ankle target follows the sole anchor. The correction is limited
        # (max_lock_shift) and fades with the contact weight, so heel-off rolls and swing are not dragged back.
        ankle_xz = ankle[:, [0, 2]]
        runs = _runs(mask)
        anchors = [np.median(ankle_xz[a:b], axis=0) for a, b in runs]
        desired = ankle_xz.copy()
        infl = np.zeros(N)
        for (a, b), anchor in zip(runs, anchors):
            desired[a:b] = anchor
            infl[a:b] = 1.0
            for k in range(1, s.fade_frames + 1):
                if a - k >= 0 and not mask[a - k] and infl[a - k] == 0.0:
                    desired[a - k] = anchor; infl[a - k] = 0.5
                if b - 1 + k < N and not mask[b - 1 + k] and infl[b - 1 + k] == 0.0:
                    desired[b - 1 + k] = anchor; infl[b - 1 + k] = 0.5
        # gaps between the fade shoulders of neighbouring contacts: blend the two anchors
        for i in range(len(runs) - 1):
            end_prev = runs[i][1] + s.fade_frames
            start_next = runs[i + 1][0] - s.fade_frames
            if start_next > end_prev:
                for f in range(end_prev, start_next):
                    t = (f - end_prev + 1) / (start_next - end_prev + 1)
                    desired[f] = (1 - t) * anchors[i] + t * anchors[i + 1]
        shift = s.lock_horizontal * w[:, None] * (desired - ankle_xz)
        mag = np.linalg.norm(shift, axis=1)
        scale = np.where(mag > s.max_lock_shift, s.max_lock_shift / np.maximum(mag, 1e-12), 1.0)
        shift = shift * scale[:, None]
        tgt[:, 0] += shift[:, 0]
        tgt[:, 2] += shift[:, 1]
        targets[side] = tgt
        report[side] = {"stanceFrames": int(mask.sum()), "contacts": len(_runs(mask)),
                        "soleBaseCm": round(float(np.percentile(sole_y, s.stance_percentile)) * 100, 2)}

    # 4. pelvis drop when a stance target is out of reach below
    drop = np.zeros(N)
    for side, J in LEGS.items():
        hip = P[:, J["hip"]]
        L1 = np.linalg.norm(Jr[J["knee"]] - Jr[J["hip"]]); L2 = np.linalg.norm(Jr[J["ankle"]] - Jr[J["knee"]])
        reach = MAX_EXTENSION * (L1 + L2)
        t = targets[side]
        horiz2 = (t[:, 0] - hip[:, 0]) ** 2 + (t[:, 2] - hip[:, 2]) ** 2
        below = t[:, 1] < hip[:, 1]
        vert_max = np.sqrt(np.maximum(reach ** 2 - horiz2, 0.0))
        need = np.where(below, (hip[:, 1] - t[:, 1]) - vert_max, 0.0)
        need = np.maximum(need, 0.0) * (weights_c[side] > 0.05)
        drop = np.maximum(drop, need)
    drop = np.minimum(drop, s.max_pelvis_drop)
    drop = _smooth_signal(drop, s.pelvis_drop_smooth_frames)
    drop = np.minimum(drop, s.max_pelvis_drop)
    if np.any(drop > 0):
        pelvis[:, 1] -= drop
        G, P = fk()
    report["pelvisDropCm"] = {"max": round(float(drop.max()) * 100, 2), "mean": round(float(drop.mean()) * 100, 2)}

    # 5. IK per leg
    for side, J in LEGS.items():
        h, k, a = J["hip"], J["knee"], J["ankle"]
        prev_pole = None
        clamped = 0
        for f in range(N):
            hip = P[f, h]; knee = P[f, k]; ankle = P[f, a]
            tgt = targets[side][f]
            if not np.all(np.isfinite(tgt)):
                continue
            new_knee, reached, dc = solve_two_bone(hip, knee, ankle, tgt, prev_pole)
            prev_pole = new_knee - hip
            if np.linalg.norm(reached - tgt) > 1e-4:
                clamped += 1
            # hip rotation: swing thigh direction
            G_hip = G[f, h]
            R1 = rotation_between(knee - hip, new_knee - hip)
            G_hip_new = R1 @ G_hip
            # knee rotation: after the hip swing the shin rotates rigidly with the thigh
            shin_after = R1 @ (ankle - knee)
            R2 = rotation_between(shin_after, reached - new_knee)
            G_knee_new = R2 @ (R1 @ G[f, k])
            parent_hip = model.parents[h]
            G_parent_hip = G[f, parent_hip]
            local[f, h] = G_parent_hip.T @ G_hip_new
            local[f, k] = G_hip_new.T @ G_knee_new
            # keep the ankle's world orientation (sole pitch unchanged)
            local[f, a] = G_knee_new.T @ G[f, a]
        report[side]["reachClampedFrames"] = int(clamped)
    # re-orthonormalise modified rotations (numerical hygiene)
    for j in (1, 2, 4, 5, 7, 8):
        for f in range(N):
            U, _, Vt = np.linalg.svd(local[f, j])
            Rn = U @ Vt
            if np.linalg.det(Rn) < 0:
                U[:, -1] *= -1
                Rn = U @ Vt
            local[f, j] = Rn
    if not (np.all(np.isfinite(local)) and np.all(np.isfinite(pelvis))):
        raise FloatingPointError("foot smoothing produced non-finite values")
    return local, pelvis, report
