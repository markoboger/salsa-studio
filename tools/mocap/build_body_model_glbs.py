"""Real SMPL-X / SMPL-H body meshes driven by the GVHMR capture of both dancers, as Three.js-ready skinned GLBs.

Companion of build_gvhmr_capture.py (same shared world: GVHMR person -> scene_camera.json -> reference person's world,
turned so the video camera looks along -Z, couple centred at x = z = 0, floor shift from the foot joints at y = 0,
340 frames at 30000/1001 fps, clips LeaderCapture / FollowerCapture, dancer roots named Leader / Follower).

Each dancer is one SkinnedMesh with the model's real template mesh (shaped by the GVHMR betas), linear blend skinning
(top 4 weights per vertex, renormalised) and one glTF joint node per model joint. Joint rest rotations are identity, so
the GVHMR global joint rotations (corrected_initial_joints.npz) become glTF local rotations R_parent^T R_joint, and the
pelvis joint gets the shared-world pelvis position: exactly SMPL LBS without pose correctives. Body joints use the
Mixamo names of the BVH rig (Hips, LeftUpLeg, ...); the hand joints keep the SMPL-X mean (relaxed) hand pose.

SMPL-X uses the 10 GVHMR betas directly. SMPL-H (AMASS, 16 betas) gets betas fitted by least squares so its 22 rest
body joints match the SMPL-X ones of the same dancer.

Plain numpy GLB writer (no Blender needed). Needs torch only to read the betas from corrected_initial.pt.

Usage (RGB MoCap runtime python):
  python3 build_body_model_glbs.py PEOPLE_DIR TAKE OUT_DIR [--leader person_0002] [--follower person_0001]
          [--models smplx,smplh] [--name salsa_basic_gvhmr] [--title "GVHMR salsa basic"]
          [--count-one 1.161] [--seconds-per-count 0.3111]

  --name sets the output file prefix (NAME_smplx.glb / NAME_smplx.meta.json, ...), --title the meta "name" prefix and
  --count-one / --seconds-per-count the beat fields of the meta (use "none" for a clip without a beat calibration yet).
  All default to the Basic Step values, so the original call is unchanged.
"""
import json, math, os, struct, sys
import numpy as np

args = sys.argv[1:]
people_dir, take, out_dir = args[:3]
opts = dict(zip(args[3::2], args[4::2]))
roles = [("Leader", opts.get("--leader", "person_0002")), ("Follower", opts.get("--follower", "person_0001"))]
NAME = opts.get("--name", "salsa_basic_gvhmr")
TITLE = opts.get("--title", "GVHMR salsa basic")
def _opt_float(key, default):
    v = opts.get(key)
    return default if v is None else (None if v.lower() == "none" else float(v))
COUNT_ONE = _opt_float("--count-one", 1.161)
SECONDS_PER_COUNT = _opt_float("--seconds-per-count", 0.3111)
VIDEO_FPS = _opt_float("--fps", 30000 / 1001)
BODY_MODELS = os.environ.get("BODY_MODELS", "/Volumes/ORICO/rgb-mocap-prototype/models/body_models")
MODELS = {
    "smplx": os.path.join(BODY_MODELS, "smplx", "SMPLX_NEUTRAL.npz"),
    "smplh": os.path.join(BODY_MODELS, "smplh", "neutral", "model.npz"),
}
COLORS = {"Leader": (0.16, 0.36, 0.86, 1.0), "Follower": (1.0, 0.42, 0.36, 1.0)}   # Salsa Studio blue / coral
FOOT_JOINTS = [7, 8, 10, 11]
BODY = ["Hips", "LeftUpLeg", "RightUpLeg", "Spine", "LeftLeg", "RightLeg", "Spine1", "LeftFoot", "RightFoot", "Spine2",
        "LeftToeBase", "RightToeBase", "Neck", "LeftShoulder", "RightShoulder", "Head", "LeftArm", "RightArm",
        "LeftForeArm", "RightForeArm", "LeftHand", "RightHand"]
FINGERS = [f + str(i) for f in ("Index", "Middle", "Pinky", "Ring", "Thumb") for i in (1, 2, 3)]
HANDS = ["LeftHand" + f for f in FINGERS] + ["RightHand" + f for f in FINGERS]
JOINT_NAMES = {"smplx": BODY + ["Jaw", "LeftEye", "RightEye"] + HANDS, "smplh": BODY + HANDS}
HAND_START = {"smplx": 25, "smplh": 22}

def take_dir(p): return os.path.join(people_dir, p, "takes", take)
def world_to_camera(p):
    return np.array(json.load(open(os.path.join(take_dir(p), "scene_camera.json")))["world_to_camera"], dtype=float)
def apply(M, pts): return pts @ M[:3, :3].T + M[:3, 3]
def rodrigues(aa):
    th = np.linalg.norm(aa)
    if th < 1e-12: return np.eye(3)
    k = aa / th; K = np.array([[0, -k[2], k[1]], [k[2], 0, -k[0]], [-k[1], k[0], 0]])
    return np.eye(3) + math.sin(th) * K + (1 - math.cos(th)) * K @ K
def quat(R):   # rotation matrices (..., 3, 3) -> glTF quaternions (..., 4) as x, y, z, w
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
def continuous(q):   # (F, 4): flip signs so neighbouring keys interpolate the short way
    q = q.copy()
    for f in range(1, len(q)):
        if np.dot(q[f], q[f - 1]) < 0: q[f] = -q[f]
    return q

# --- shared world, identical to build_gvhmr_capture.py ---------------------------------------------------------------
ref = roles[0][1]
W_ref = world_to_camera(ref)
forward = W_ref[2, :3]
phi = math.atan2(forward[0], forward[2]); theta = math.pi - phi
c, s = math.cos(theta), math.sin(theta)
R_yaw = np.array([[c, 0, s, 0], [0, 1, 0, 0], [-s, 0, c, 0], [0, 0, 0, 1]])
to_shared = {p: R_yaw @ np.linalg.inv(W_ref) @ world_to_camera(p) for _, p in roles}
raw = {p: np.load(os.path.join(take_dir(p), "corrected_initial_joints.npz")) for _, p in roles}
Jsh = {p: apply(to_shared[p], raw[p]["joints"].astype(float)) for _, p in roles}
pelvis = np.concatenate([Jsh[p][:, 0] for _, p in roles])
floor = float(np.percentile(np.concatenate([Jsh[p][:, FOOT_JOINTS, 1].min(1) for _, p in roles]), 5)) - 0.03
centre = np.array([pelvis[:, 0].mean(), floor, pelvis[:, 2].mean()])
T = np.eye(4); T[:3, 3] = -centre
A = {p: T @ to_shared[p] for _, p in roles}
N = min(len(raw[p]["joints"]) for _, p in roles)
JW = {p: apply(A[p], raw[p]["joints"][:N].astype(float)) for _, p in roles}                        # (N, 22, 3) world
RW = {p: np.einsum("ij,fkjl->fkil", A[p][:3, :3], raw[p]["rotations"][:N].astype(float)) for _, p in roles}   # global

def betas_of(p):
    import torch
    d = torch.load(os.path.join(take_dir(p), "corrected_initial.pt"), map_location="cpu", weights_only=False)
    return d["smpl_params_global"]["betas"].numpy().astype(float).mean(0)

smplx = np.load(MODELS["smplx"], allow_pickle=True)
HAND_MEAN = np.concatenate([smplx["hands_meanl"], smplx["hands_meanr"]]).reshape(30, 3).astype(float)
def shaped(z, betas):
    nb = len(betas)
    v = z["v_template"].astype(float) + np.einsum("vcb,b->vc", z["shapedirs"][:, :, :nb].astype(float), betas)
    return v, z["J_regressor"].astype(float) @ v
def fit_smplh_betas(zh, target_rel):   # least squares: SMPL-H 22 body joints (relative to pelvis) -> SMPL-X ones
    Jr = zh["J_regressor"][:22].astype(float); sd = zh["shapedirs"].astype(float)
    J0 = Jr @ zh["v_template"].astype(float)
    B = np.einsum("jv,vcb->jcb", Jr, sd)               # (22, 3, 16)
    Brel = (B - B[:1]).reshape(-1, sd.shape[2]); y = (target_rel - (J0 - J0[:1])).reshape(-1)
    lam = 1e-4
    return np.linalg.solve(Brel.T @ Brel + lam * np.eye(Brel.shape[1]), Brel.T @ y)

class Glb:
    def __init__(self): self.bin = bytearray(); self.j = {"asset": {"version": "2.0", "generator": "salsa-studio build_body_model_glbs.py"},
                                                  "scene": 0, "scenes": [{"name": "Scene", "nodes": []}], "nodes": [], "meshes": [],
                                                  "materials": [], "skins": [], "animations": [], "accessors": [], "bufferViews": [],
                                                  "buffers": []}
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
            f.write(struct.pack("<I4s", len(self.bin), b"BIN\x00")); f.write(bytes(self.bin))

def normals(v, f):
    fn = np.cross(v[f[:, 1]] - v[f[:, 0]], v[f[:, 2]] - v[f[:, 0]])
    n = np.zeros_like(v)
    for k in range(3): np.add.at(n, f[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)

def build(model, out_glb, out_meta):
    z = smplx if model == "smplx" else np.load(MODELS[model], allow_pickle=True)
    names = JOINT_NAMES[model]; nj = len(names)
    parents = z["kintree_table"][0].astype(np.int64); parents[0] = -1
    assert len(parents) == nj, (model, len(parents), nj)
    faces = z["f"].astype(np.uint32)
    g = Glb(); times = np.arange(N, dtype=np.float32) / np.float32(VIDEO_FPS)
    t_acc = g.acc(times, 5126, "SCALAR", minmax=True)
    meta_dancers = []
    for role, person in roles:
        bx = betas_of(person)
        vx, jx = shaped(smplx, bx)
        if model == "smplx": betas = bx; v, Jr = vx, jx
        else:
            betas = fit_smplh_betas(z, jx[:22] - jx[:1]); v, Jr = shaped(z, betas)
        fit_err = float(np.abs((Jr[:22] - Jr[:1]) - (jx[:22] - jx[:1])).max())
        # joints, rest rotations identity: translation = offset to parent; hands in the SMPL-X mean (relaxed) pose
        first = len(g.j["nodes"])
        rest_rot = [np.eye(3)] * nj
        for k in range(30): rest_rot[HAND_START[model] + k] = rodrigues(HAND_MEAN[k])
        Rg, Jw = RW[person], JW[person]
        local = np.repeat(np.eye(3)[None, None], N, 0).repeat(22, 1)
        local[:, 0] = Rg[:, 0]
        for j in range(1, 22): local[:, j] = np.einsum("fji,fjk->fik", Rg[:, parents[j]][:, None][:, 0][:, None].repeat(1, 1), Rg[:, j][:, None])[:, 0] if False else np.einsum("fij,fik->fjk", Rg[:, parents[j]], Rg[:, j])
        q = np.stack([continuous(quat(local[:, j])) for j in range(22)], 1).astype(np.float32)   # (N, 22, 4)
        for j in range(nj):
            n = {"name": names[j]}
            if j == 0: n["translation"] = [float(x) for x in Jw[0, 0]]
            else: n["translation"] = [float(x) for x in Jr[j] - Jr[parents[j]]]
            r = q[0, j] if j < 22 else quat(rest_rot[j]).astype(np.float32)
            n["rotation"] = [float(x) for x in r]
            g.node(n)
        for j in range(1, nj): g.j["nodes"][first + parents[j]].setdefault("children", []).append(first + j)
        ibm = np.repeat(np.eye(4, dtype=np.float32)[None], nj, 0)
        ibm[:, :3, 3] = -Jr.astype(np.float32)
        ibm_acc = g.acc(ibm.transpose(0, 2, 1).reshape(nj, 16), 5126, "MAT4")   # column-major
        g.j["skins"].append({"name": role + "Skin", "joints": list(range(first, first + nj)), "skeleton": first,
                             "inverseBindMatrices": ibm_acc})
        skin = len(g.j["skins"]) - 1
        W = z["weights"].astype(float)
        top = np.argsort(-W, axis=1)[:, :4]
        tw = np.take_along_axis(W, top, 1); tw = np.clip(tw, 0, None); tw /= tw.sum(1, keepdims=True)
        lost = float((1 - np.take_along_axis(W, top, 1).sum(1)).max())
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
        # animation: pelvis translation + 22 body joint rotations (hands, jaw and eyes stay in their rest pose)
        samplers, channels = [], []
        tr = g.acc(Jw[:, 0].astype(np.float32), 5126, "VEC3")
        samplers.append({"input": t_acc, "output": tr, "interpolation": "LINEAR"})
        channels.append({"sampler": 0, "target": {"node": first, "path": "translation"}})
        for j in range(22):
            samplers.append({"input": t_acc, "output": g.acc(q[:, j], 5126, "VEC4"), "interpolation": "LINEAR"})
            channels.append({"sampler": len(samplers) - 1, "target": {"node": first + j, "path": "rotation"}})
        g.j["animations"].append({"name": role + "Capture", "samplers": samplers, "channels": channels})
        # check: forward kinematics of the exported skeleton vs the shared-world GVHMR joints
        pos = np.zeros((N, 22, 3)); pos[:, 0] = Jw[:, 0]
        for j in range(1, 22): pos[:, j] = pos[:, parents[j]] + np.einsum("fij,j->fi", Rg[:, parents[j]], Jr[j] - Jr[parents[j]])
        fk_err = float(np.linalg.norm(pos - Jw, axis=2).max())
        # posed mesh (LBS, capped weights) at a few frames: lowest vertex = sole height
        soles = []
        for f in range(0, N, 10):
            G = np.zeros((nj, 3, 3)); P = np.zeros((nj, 3))
            for j in range(nj):
                Rl = local[f, j] if j < 22 else rest_rot[j]
                if j == 0: G[0] = Rl; P[0] = Jw[f, 0]
                else: G[j] = G[parents[j]] @ Rl; P[j] = P[parents[j]] + G[parents[j]] @ (Jr[j] - Jr[parents[j]])
            vv = np.zeros_like(v)
            for k in range(4):
                jj = top[:, k]
                vv += tw[:, k:k + 1] * (np.einsum("vij,vj->vi", G[jj], v - Jr[jj]) + P[jj])
            soles.append(float(vv[:, 1].min()))
        meta_dancers.append({"role": role, "person": person, "animation": role + "Capture", "joints": nj,
                             "betas": [round(float(b), 4) for b in betas], "smplhBetaFitMaxErrorMetres": round(fit_err, 4) if model == "smplh" else None,
                             "maxFkJointErrorMetres": round(fk_err, 4), "maxSkinWeightDroppedByTop4": round(lost, 4),
                             "soleHeightMetres": {"min": round(min(soles), 3), "median": round(float(np.median(soles)), 3), "max": round(max(soles), 3)},
                             "pelvisStart": [round(float(x), 4) for x in Jw[0, 0]]})
    g.write(out_glb)
    lead, follow = JW[roles[0][1]], JW[roles[1][1]]
    gap = np.linalg.norm((lead[:, 0] - follow[:, 0])[:, [0, 2]], axis=1)
    meta = {"name": TITLE + " on " + ("SMPL-X Neutral" if model == "smplx" else "AMASS SMPL-H Neutral"),
            "asset": os.path.basename(out_glb), "model": MODELS[model], "vertices": int(len(z["v_template"])),
            "triangles": int(len(faces)), "joints": nj, "frames": int(N), "fps": VIDEO_FPS,
            "durationSeconds": round((N - 1) / VIDEO_FPS, 4), "countOneSeconds": COUNT_ONE, "secondsPerCount": SECONDS_PER_COUNT,
            "coordinateSystem": "glTF: Y up, metres, video camera looks along -Z, floor at y = 0, couple centred at x = z = 0 (as salsa_basic_gvhmr_capture.glb)",
            "floorShiftMetres": round(floor, 4), "dancers": meta_dancers,
            "partnerDistanceMetres": {"start": round(float(gap[0]), 3), "median": round(float(np.median(gap)), 3),
                                      "min": round(float(gap.min()), 3), "max": round(float(gap.max()), 3)},
            "notes": "Linear blend skinning without pose correctives; top-4 weights; fingers in the SMPL-X mean hand pose (no finger tracking)."}
    json.dump(meta, open(out_meta, "w"), indent=2)
    print("EXPORTED", out_glb, os.path.getsize(out_glb), json.dumps(meta_dancers))

for m in opts.get("--models", "smplx,smplh").split(","):
    build(m, os.path.join(out_dir, NAME + "_" + m + ".glb"), os.path.join(out_dir, NAME + "_" + m + ".meta.json"))
