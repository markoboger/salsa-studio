"""Real SMPL-X / SMPL-H body meshes driven by FlowHMR capture (including 30 animated finger joints + foot-lock).

Companion to build_body_model_glbs.py for FlowHMR takes:
- Body pose (22 joints) & foot-locked pelvis come from corrected_initial_joints.npz + scene_camera.json
- All 30 animated finger joint rotations come from corrected_initial.pt (rot6d[:, :, 22:52, :])
  using FlowHMR's exact column-interleaved (3, 2) Gram-Schmidt 6D->3x3 convention.
- Slim neutral body proportions matching SMPL-X Neutral (Clothed) (avoids SMPL-H->SMPL-X beta fit blow-up).
- Two-dancer XZ couple alignment removes independent monocular root drift and depth/lateral bias while preserving
  foot-floor contact (Y untouched).

Usage (RGB MoCap runtime python):
  python3 build_flowhmr_glbs.py PEOPLE_DIR TAKE OUT_DIR [--leader person_0002] [--follower person_0001]
          [--models smplx,smplh] [--name salsa_basic_flowhmr] [--title "FlowHMR salsa basic"]
          [--count-one 1.161] [--seconds-per-count 0.3111] [--allow-single 0] [--couple-align 1]
"""
import json, math, os, struct, sys
import numpy as np

args = sys.argv[1:]
people_dir, take, out_dir = args[:3]
opts = dict(zip(args[3::2], args[4::2]))
roles = [("Leader", opts.get("--leader", "person_0002")), ("Follower", opts.get("--follower", "person_0001"))]
NAME = opts.get("--name", "salsa_basic_flowhmr")
TITLE = opts.get("--title", "FlowHMR salsa basic")
ALLOW_SINGLE = opts.get("--allow-single", "0") in ("1", "true", "yes")
COUPLE_ALIGN = opts.get("--couple-align", "1") in ("1", "true", "yes")

def _opt_float(key, default):
    v = opts.get(key)
    return default if v is None else (None if v.lower() == "none" else float(v))

COUNT_ONE = _opt_float("--count-one", 1.161)
SECONDS_PER_COUNT = _opt_float("--seconds-per-count", 0.3111)
VIDEO_FPS = 30000 / 1001
BODY_MODELS = os.environ.get("BODY_MODELS", "/Volumes/ORICO/rgb-mocap-prototype/models/body_models")
MODELS = {
    "smplx": os.path.join(BODY_MODELS, "smplx", "SMPLX_NEUTRAL.npz"),
    "smplh": os.path.join(BODY_MODELS, "smplh", "neutral", "model.npz"),
}
COLORS = {"Leader": (0.16, 0.36, 0.86, 1.0), "Follower": (1.0, 0.42, 0.36, 1.0)}
# Slim neutral proportions matching SMPL-X Neutral (Clothed) (chestDepth ~0.23m, natural hip->ankle ~0.88m)
SLIM_BETAS = {
    "Leader":   np.array([ 0.3, -1.0, -0.3, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], dtype=float),
    "Follower": np.array([-0.2, -1.0, -0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], dtype=float),
}
FOOT_JOINTS = [7, 8, 10, 11]
BODY = ["Hips", "LeftUpLeg", "RightUpLeg", "Spine", "LeftLeg", "RightLeg", "Spine1", "LeftFoot", "RightFoot", "Spine2",
        "LeftToeBase", "RightToeBase", "Neck", "LeftShoulder", "RightShoulder", "Head", "LeftArm", "RightArm",
        "LeftForeArm", "RightForeArm", "LeftHand", "RightHand"]
FINGERS = [f + str(i) for f in ("Index", "Middle", "Pinky", "Ring", "Thumb") for i in (1, 2, 3)]
HANDS = ["LeftHand" + f for f in FINGERS] + ["RightHand" + f for f in FINGERS]
JOINT_NAMES = {"smplx": BODY + ["Jaw", "LeftEye", "RightEye"] + HANDS, "smplh": BODY + HANDS}
HAND_START = {"smplx": 25, "smplh": 22}

def take_dir(p): return os.path.join(people_dir, p, "takes", take)
def has_take(p): return os.path.isfile(os.path.join(take_dir(p), "corrected_initial_joints.npz"))

present = [(r, p) for r, p in roles if has_take(p)]
if not present:
    raise SystemExit(f"No FlowHMR takes found under {people_dir} for {take}")
if len(present) < len(roles) and not ALLOW_SINGLE:
    missing = [p for _, p in roles if not has_take(p)]
    raise SystemExit(f"Missing FlowHMR take for {missing}; pass --allow-single 1 to build solo preview")

def world_to_camera(p):
    return np.array(json.load(open(os.path.join(take_dir(p), "scene_camera.json")))["world_to_camera"], dtype=float)

def apply(M, pts): return pts @ M[:3, :3].T + M[:3, 3]

def rot6d_to_rotmat(x):
    """FlowHMR exact column-interleaved (3, 2) 6D -> 3x3 rotation matrix."""
    m = x.reshape(*x.shape[:-1], 3, 2)
    a1, a2 = m[..., 0], m[..., 1]
    b1 = a1 / np.maximum(np.linalg.norm(a1, axis=-1, keepdims=True), 1e-12)
    b2 = a2 - (b1 * a2).sum(axis=-1, keepdims=True) * b1
    b2 = b2 / np.maximum(np.linalg.norm(b2, axis=-1, keepdims=True), 1e-12)
    b3 = np.cross(b1, b2)
    return np.stack([b1, b2, b3], axis=-1)

def quat(R):
    R = np.asarray(R, dtype=float); shp = R.shape[:-2]; R = R.reshape(-1, 3, 3); q = np.zeros((len(R), 4))
    for i, m in enumerate(R):
        t = np.trace(m)
        if t > 0:
            s = math.sqrt(t + 1) * 2; q[i] = [(m[2, 1] - m[1, 2]) / s, (m[0, 2] - m[2, 0]) / s, (m[1, 0] - m[0, 1]) / s, s / 4]
        elif m[0, 0] > m[1, 1] and m[0, 0] > m[2, 2]:
            s = math.sqrt(1 + m[0, 0] - m[1, 1] - m[2, 2]) * 2; q[i] = [s / 4, (m[0, 1] + m[1, 0]) / s, (m[0, 2] + m[2, 0]) / s, (m[2, 1] - m[1, 2]) / s]
        elif m[1, 1] > m[2, 2]:
            s = math.sqrt(1 + m[1, 1] - m[0, 0] - m[2, 2]) * 2; q[i] = [(m[0, 1] + m[1, 0]) / s, s / 4, (m[1, 2] + m[2, 1]) / s, (m[0, 2] - m[2, 0]) / s]
        else:
            s = math.sqrt(1 + m[2, 2] - m[0, 0] - m[1, 1]) * 2; q[i] = [(m[0, 2] + m[2, 0]) / s, (m[1, 2] + m[2, 1]) / s, s / 4, (m[1, 0] - m[0, 1]) / s]
    q /= np.linalg.norm(q, axis=1, keepdims=True)
    return q.reshape(shp + (4,))

def continuous(q):
    q = q.copy()
    for f in range(1, len(q)):
        if np.dot(q[f], q[f - 1]) < 0: q[f] = -q[f]
    return q

# --- shared world ---
ref = present[0][1]
W_ref = world_to_camera(ref)
forward = W_ref[2, :3]
phi = math.atan2(forward[0], forward[2]); theta = math.pi - phi
c, s = math.cos(theta), math.sin(theta)
R_yaw = np.array([[c, 0, s, 0], [0, 1, 0, 0], [-s, 0, c, 0], [0, 0, 0, 1]])
to_shared = {p: R_yaw @ np.linalg.inv(W_ref) @ world_to_camera(p) for _, p in present}
raw = {p: np.load(os.path.join(take_dir(p), "corrected_initial_joints.npz")) for _, p in present}
N = min(len(raw[p]["joints"]) for _, p in present)
Jsh = {p: apply(to_shared[p], raw[p]["joints"][:N].astype(float)) for _, p in present}

# --- two-dancer smooth per-frame XZ couple synchronization (QP; Y / floor contact untouched) ---
align_info = {"enabled": False}
if COUPLE_ALIGN and len(present) == 2:
    pL, pF = roles[0][1], roles[1][1]
    L, F = Jsh[pL].copy(), Jsh[pF].copy()
    RF = np.einsum("ij,fkjl->fkil", to_shared[pF][:3, :3], raw[pF]["rotations"][:N].astype(float))
    # Follower upper-back surface target for Leader RightHand(21): 0.12m behind Spine2(9) along -facing_xz
    f_fwd = RF[:, 9, :, 2][:, [0, 2]]
    f_fwd /= np.maximum(np.linalg.norm(f_fwd, axis=1, keepdims=True), 1e-8)
    F_back_xz = F[:, 9, [0, 2]] - 0.12 * f_fwd
    # Hand-hold target for Leader LeftHand(20) <-> Follower RightHand(21) with 0.08m wrist-center clearance
    d_h_raw = F[:, 21, [0, 2]] - L[:, 20, [0, 2]]
    u_h = -d_h_raw / np.maximum(np.linalg.norm(d_h_raw, axis=1, keepdims=True), 1e-8)
    target_h = d_h_raw + 0.08 * u_h
    target_b = F_back_xz - L[:, 21, [0, 2]]
    # Soft pelvis spacing target (0.42m along current L->F direction) to prevent torso penetration
    rel_p = L[:, 0, [0, 2]] - F[:, 0, [0, 2]]
    u_p = rel_p / np.maximum(np.linalg.norm(rel_p, axis=1, keepdims=True), 1e-8)
    target_p = 0.42 * u_p - rel_p
    # Solve smooth pentadiagonal QP for per-frame delta_xz(t) (applied +-0.5 symmetrically to preserve couple CoM)
    D1 = np.zeros((N - 1, N)); D1[np.arange(N - 1), np.arange(N - 1)] = -1; D1[np.arange(N - 1), np.arange(1, N)] = 1
    D2 = np.zeros((N - 2, N)); D2[np.arange(N - 2), np.arange(N - 2)] = 1; D2[np.arange(N - 2), np.arange(1, N - 1)] = -2; D2[np.arange(N - 2), np.arange(2, N)] = 1
    wh, wb, wp, lam1, lam2 = 1.0, 0.9, 1.0, 100.0, 1200.0
    A_qp = (wh + wb + wp) * np.eye(N) + lam1 * (D1.T @ D1) + lam2 * (D2.T @ D2)
    delta = np.linalg.solve(A_qp, wh * target_h + wb * target_b + wp * target_p)  # (N, 2)
    # Soft pelvis clearance guard (>= 0.34m) followed by smooth pass so no frame clips torsos or spikes velocity
    rel_after = rel_p + delta
    dist_after = np.linalg.norm(rel_after, axis=1)
    too_close = dist_after < 0.34
    if np.any(too_close):
        push = np.zeros_like(delta)
        u_after = rel_after[too_close] / np.maximum(dist_after[too_close, None], 1e-8)
        push[too_close] = (0.34 - dist_after[too_close, None]) * u_after
        delta = np.linalg.solve(np.eye(N) + 20.0 * (D1.T @ D1) + 200.0 * (D2.T @ D2), delta + push)
    L[:, :, 0] += 0.5 * delta[:, 0:1]; F[:, :, 0] -= 0.5 * delta[:, 0:1]
    L[:, :, 2] += 0.5 * delta[:, 1:2]; F[:, :, 2] -= 0.5 * delta[:, 1:2]
    Jsh[pL], Jsh[pF] = L, F
    slide_v = np.linalg.norm(0.5 * np.diff(delta, axis=0) * VIDEO_FPS, axis=1)
    align_info = {
        "enabled": True,
        "method": "smooth_per_frame_qp_xz",
        "weights": {"hand": wh, "back": wb, "pelvis": wp, "lam1": lam1, "lam2": lam2},
        "meanDeltaXZMetres": [round(float(delta[:, 0].mean()), 4), round(float(delta[:, 1].mean()), 4)],
        "addedFootSlideVelocityMps": {"median": round(float(np.median(slide_v)), 4), "max": round(float(slide_v.max()), 4)},
    }

pelvis = np.concatenate([Jsh[p][:, 0] for _, p in present])
floor = float(np.percentile(np.concatenate([Jsh[p][:, FOOT_JOINTS, 1].min(1) for _, p in present]), 5)) - 0.03
centre = np.array([pelvis[:, 0].mean(), floor, pelvis[:, 2].mean()])
JW = {p: Jsh[p] - centre for _, p in present}
RW = {p: np.einsum("ij,fkjl->fkil", to_shared[p][:3, :3], raw[p]["rotations"][:N].astype(float)) for _, p in present}

def flow_hands(p):
    import torch
    d = torch.load(os.path.join(take_dir(p), "corrected_initial.pt"), map_location="cpu", weights_only=False)
    hand_rot6d = d["rot6d"][0, :N, 22:52, :].numpy().astype(float)
    return rot6d_to_rotmat(hand_rot6d)

smplx = np.load(MODELS["smplx"], allow_pickle=True)
smplh = np.load(MODELS["smplh"], allow_pickle=True)

def shaped(z, betas):
    nb = min(len(betas), z["shapedirs"].shape[2])
    v = z["v_template"].astype(float) + np.einsum("vcb,b->vc", z["shapedirs"][:, :, :nb].astype(float), betas[:nb])
    return v, z["J_regressor"].astype(float) @ v

class Glb:
    def __init__(self):
        self.bin = bytearray()
        self.j = {"asset": {"version": "2.0", "generator": "salsa-studio build_flowhmr_glbs.py"},
                  "scene": 0, "scenes": [{"name": "Scene", "nodes": []}], "nodes": [], "meshes": [],
                  "materials": [], "skins": [], "animations": [], "accessors": [], "bufferViews": [], "buffers": []}
    def view(self, data, target=None):
        while len(self.bin) % 4: self.bin.append(0)
        bv = {"buffer": 0, "byteOffset": len(self.bin), "byteLength": len(data)}
        if target: bv["target"] = target
        self.bin += data; self.j["bufferViews"].append(bv); return len(self.j["bufferViews"]) - 1
    def acc(self, arr, ctype, typ, target=None, minmax=False, normalized=False):
        arr = np.ascontiguousarray(arr)
        a = {"bufferView": self.view(arr.tobytes(), target), "componentType": ctype, "count": int(arr.shape[0]), "type": typ}
        if normalized: a["normalized"] = True
        if minmax:
            flat = arr.reshape(arr.shape[0], -1)
            a["min"] = [float(x) for x in flat.min(0)]; a["max"] = [float(x) for x in flat.max(0)]
        self.j["accessors"].append(a); return len(self.j["accessors"]) - 1
    def node(self, n): self.j["nodes"].append(n); return len(self.j["nodes"]) - 1
    def write(self, path):
        while len(self.bin) % 4: self.bin.append(0)
        self.j["buffers"] = [{"byteLength": len(self.bin)}]
        js = json.dumps(self.j, separators=(",", ":")).encode()
        while len(js) % 4: js += b" "
        total = 12 + 8 + len(js) + 8 + len(self.bin)
        with open(path, "wb") as f:
            f.write(struct.pack("<4sII", b"glTF", 2, total))
            f.write(struct.pack("<I4s", len(js), b"JSON")); f.write(js)
            f.write(struct.pack("<I4s", len(self.bin), b"BIN" + bytes([0]))); f.write(bytes(self.bin))

def normals(v, f):
    fn = np.cross(v[f[:, 1]] - v[f[:, 0]], v[f[:, 2]] - v[f[:, 0]])
    n = np.zeros_like(v)
    for k in range(3): np.add.at(n, f[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)

def build(model, out_glb, out_meta):
    z = smplx if model == "smplx" else smplh
    names = JOINT_NAMES[model]; nj = len(names); hs = HAND_START[model]
    parents = z["kintree_table"][0].astype(np.int64); parents[0] = -1
    faces = z["f"].astype(np.uint32)
    g = Glb(); times = np.arange(N, dtype=np.float32) / np.float32(VIDEO_FPS)
    t_acc = g.acc(times, 5126, "SCALAR", minmax=True)
    meta_dancers = []
    for role, person in roles:
        is_present = has_take(person)
        betas = SLIM_BETAS[role] if model == "smplx" else np.concatenate([SLIM_BETAS[role], np.zeros(6)])
        v, Jr = shaped(z, betas)
        W = z["weights"].astype(float)
        top = np.argsort(-W, axis=1)[:, :4]
        tw = np.take_along_axis(W, top, 1); tw = np.clip(tw, 0, None); tw /= tw.sum(1, keepdims=True)
        if is_present:
            hand_R = flow_hands(person)
            Rg, Jw = RW[person], JW[person].copy()
            local = np.repeat(np.eye(3)[None, None], N, 0).repeat(nj, 1)
            local[:, 0] = Rg[:, 0]
            for j in range(1, 22):
                local[:, j] = np.einsum("fij,fik->fjk", Rg[:, parents[j]], Rg[:, j])
            local[:, hs:hs + 30] = hand_R
            # Adjust per-dancer vertical offset so posed mesh soles sit cleanly on y = 0.00
            soles_pre = []
            for f in range(0, N, 10):
                G = np.zeros((nj, 3, 3)); P = np.zeros((nj, 3))
                for j in range(nj):
                    Rl = local[f, j]
                    if j == 0: G[0] = Rl; P[0] = Jw[f, 0]
                    else: G[j] = G[parents[j]] @ Rl; P[j] = P[parents[j]] + G[parents[j]] @ (Jr[j] - Jr[parents[j]])
                vv = np.zeros_like(v)
                for k in range(4):
                    jj = top[:, k]
                    vv += tw[:, k:k + 1] * (np.einsum("vij,vj->vi", G[jj], v - Jr[jj]) + P[jj])
                soles_pre.append(float(vv[:, 1].min()))
            sole_shift = float(np.percentile(soles_pre, 5))
            Jw[:, :, 1] -= sole_shift
            soles = [s - sole_shift for s in soles_pre]
        else:
            Jw = np.zeros((N, 22, 3), dtype=float); Jw[:, 0] = np.array([0.0, -10.0, 0.0])
            local = np.repeat(np.eye(3)[None, None], N, 0).repeat(nj, 1)
            soles = [0.0]
        q = np.stack([continuous(quat(local[:, j])) for j in range(nj)], 1).astype(np.float32)
        first = len(g.j["nodes"])
        for j in range(nj):
            n = {"name": names[j]}
            if j == 0: n["translation"] = [float(x) for x in Jw[0, 0]]
            else: n["translation"] = [float(x) for x in Jr[j] - Jr[parents[j]]]
            n["rotation"] = [float(x) for x in q[0, j]]
            g.node(n)
        for j in range(1, nj): g.j["nodes"][first + parents[j]].setdefault("children", []).append(first + j)
        ibm = np.repeat(np.eye(4, dtype=np.float32)[None], nj, 0)
        ibm[:, :3, 3] = -Jr.astype(np.float32)
        ibm_acc = g.acc(ibm.transpose(0, 2, 1).reshape(nj, 16), 5126, "MAT4")
        g.j["skins"].append({"name": role + "Skin", "joints": list(range(first, first + nj)), "skeleton": first,
                             "inverseBindMatrices": ibm_acc})
        skin = len(g.j["skins"]) - 1
        g.j["materials"].append({"name": role + "Material", "pbrMetallicRoughness": {"baseColorFactor": list(COLORS[role]),
                                 "metallicFactor": 0.0, "roughnessFactor": 0.62}, "doubleSided": False})
        prim = {"attributes": {"POSITION": g.acc(v.astype(np.float32), 5126, "VEC3", 34962, minmax=True),
                               "NORMAL": g.acc(normals(v, faces.astype(np.int64)).astype(np.float32), 5126, "VEC3", 34962),
                               "JOINTS_0": g.acc(top.astype(np.uint16), 5123, "VEC4", 34962),
                               "WEIGHTS_0": g.acc(tw.astype(np.float32), 5126, "VEC4", 34962)},
                "indices": g.acc(faces.reshape(-1), 5125, "SCALAR", 34963), "material": len(g.j["materials"]) - 1, "mode": 4}
        g.j["meshes"].append({"name": role + "Body", "primitives": [prim]})
        mesh_node = g.node({"name": role + "Body", "mesh": len(g.j["meshes"]) - 1, "skin": skin})
        root = g.node({"name": role, "children": [first, mesh_node]})
        g.j["scenes"][0]["nodes"].append(root)
        samplers, channels = [], []
        tr = g.acc(Jw[:, 0].astype(np.float32), 5126, "VEC3")
        samplers.append({"input": t_acc, "output": tr, "interpolation": "LINEAR"})
        channels.append({"sampler": 0, "target": {"node": first, "path": "translation"}})
        anim_joints = list(range(22)) + list(range(hs, hs + 30))
        for j in anim_joints:
            samplers.append({"input": t_acc, "output": g.acc(q[:, j], 5126, "VEC4"), "interpolation": "LINEAR"})
            channels.append({"sampler": len(samplers) - 1, "target": {"node": first + j, "path": "rotation"}})
        g.j["animations"].append({"name": role + "Capture", "samplers": samplers, "channels": channels})
        meta_dancers.append({"role": role, "person": person, "present": is_present, "animation": role + "Capture",
                             "joints": nj, "animatedJoints": len(anim_joints), "fingerTracking": is_present,
                             "betas": [round(float(b), 4) for b in betas[:10]],
                             "soleHeightMetres": {"min": round(min(soles), 3), "median": round(float(np.median(soles)), 3), "max": round(max(soles), 3)},
                             "pelvisStart": [round(float(x), 4) for x in Jw[0, 0]]})
    os.makedirs(out_dir, exist_ok=True)
    g.write(out_glb)
    meta = {"name": TITLE + " on " + ("SMPL-X Neutral" if model == "smplx" else "AMASS SMPL-H Neutral"),
            "asset": os.path.basename(out_glb), "source": "flowhmr", "model": MODELS[model],
            "joints": nj, "animatedBodyAndFingerJoints": 52, "frames": int(N), "fps": VIDEO_FPS,
            "durationSeconds": round((N - 1) / VIDEO_FPS, 4), "countOneSeconds": COUNT_ONE, "secondsPerCount": SECONDS_PER_COUNT,
            "coupleAlignment": align_info, "dancers": meta_dancers,
            "notes": "FlowHMR SMPL-H capture with every-frame SAM 3D Body (--no-fast-sam), 30 animated finger joints, slim neutral betas, Foot Lock, and XZ couple alignment."}
    json.dump(meta, open(out_meta, "w"), indent=2)
    print("EXPORTED", out_glb, os.path.getsize(out_glb), json.dumps(meta_dancers))

for m in opts.get("--models", "smplx,smplh").split(","):
    build(m, os.path.join(out_dir, NAME + "_" + m + ".glb"), os.path.join(out_dir, NAME + "_" + m + ".meta.json"))
