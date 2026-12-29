"""PromptHMR results.pkl -> Salsa Studio SMPL-X Neutral skinned GLB (+ .meta.json), same layout as the GVHMR / FlowHMR exports.

Input : <results.pkl> written by PromptHMR (joblib/pickle dict) with people[1|2]["smplx_world"] =
        pose (N, 165) axis-angle (55 SMPL-X joints, local rotations), shape (N, 10), trans (N, 3), and
        camera_world (Rwc: camera -> world). The world is gravity aligned and Y up, the first camera looks along -Z
        (checked against the GVHMR exports of the same videos: best yaw alignment 0 deg for every clip).
Output: <out_dir>/<name>.glb with dancer roots Leader / Follower, 55 SMPL-X joint nodes (Mixamo body names), meshes
        LeaderBody / FollowerBody and clips LeaderCapture / FollowerCapture (pelvis translation + 55 joint rotations),
        plus <name>.meta.json. The clothed version is built from this GLB by build_clothed_smplx_glb.py (unchanged).

Conventions of the existing exports (build_body_model_glbs.py): glTF Y up, metres, floor at y = 0 (5th percentile of the
lowest foot-joint height minus 3 cm), couple centred at x = z = 0 (mean pelvis), 30000/1001 fps, linear blend skinning
without pose correctives, top-4 weights. Unlike the GVHMR export, the jaw, eyes and all 30 finger joints are animated
from the PromptHMR pose when PromptHMR tracked the hands (has_hands). Without hand tracking PromptHMR writes a
placeholder finger pose (every finger axis-angle component = 1.2092, i.e. ~120 deg about the diagonal, which twists
every finger joint), so then the 30 finger joints get the SMPL-X mean (relaxed) hand pose as a fixed rest rotation,
exactly like the GVHMR export (build_body_model_glbs.py). --hands auto|mean|tracked overrides this.

Leader / follower: PromptHMR track ids are not roles. By default the taller dancer (larger median pelvis height, which
matches the GVHMR leader/follower assignment of all six Library of Dance clips) becomes the leader; --leader 1|2 forces it.

Usage:
  python3 convert_prompthmr_to_salsa_glb.py RESULTS_PKL OUT_DIR --name salsa_basic_prompthmr_smplx
          [--title "PromptHMR salsa basic"] [--leader auto|1|2] [--fps 29.97]
          [--count-one 1.161|none] [--seconds-per-count 0.3111|none] [--model SMPLX_NEUTRAL.npz]
          [--hands auto|mean|tracked] [--foot-smooth | --no-foot-smooth]
  --foot-smooth  temporal One-Euro smoothing of pelvis and leg rotations plus stance detection and analytical
                 two-bone Foot-IK (foot_smoothing.py). Off by default: without it the export is unchanged.
"""
import argparse, json, math, os, pickle, struct, sys
import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

BODY_MODELS = os.environ.get("BODY_MODELS", "/Volumes/ORICO/rgb-mocap-prototype/models/body_models")
DEFAULT_MODEL = os.path.join(BODY_MODELS, "smplx", "SMPLX_NEUTRAL.npz")
VIDEO_FPS = 30000 / 1001
COLORS = {"Leader": (0.16, 0.36, 0.86, 1.0), "Follower": (1.0, 0.42, 0.36, 1.0)}   # Salsa Studio blue / coral
FOOT_JOINTS = [7, 8, 10, 11]
BODY = ["Hips", "LeftUpLeg", "RightUpLeg", "Spine", "LeftLeg", "RightLeg", "Spine1", "LeftFoot", "RightFoot", "Spine2",
        "LeftToeBase", "RightToeBase", "Neck", "LeftShoulder", "RightShoulder", "Head", "LeftArm", "RightArm",
        "LeftForeArm", "RightForeArm", "LeftHand", "RightHand"]
FINGERS = [f + str(i) for f in ("Index", "Middle", "Pinky", "Ring", "Thumb") for i in (1, 2, 3)]
HANDS = ["LeftHand" + f for f in FINGERS] + ["RightHand" + f for f in FINGERS]
JOINT_NAMES = BODY + ["Jaw", "LeftEye", "RightEye"] + HANDS


# ------------------------------------------------------------------ input ------------------------------------------
def load_results(path):
    """PromptHMR stores results.pkl with joblib (numpy arrays); fall back to plain pickle."""
    try:
        import joblib
        return joblib.load(path)
    except Exception:
        with open(path, "rb") as f:
            return pickle.load(f)


def world_params(results):
    """{person_id: {"pose": (N,55,3), "betas": (10,), "trans": (N,3)}} from people[*]["smplx_world"]."""
    people = results.get("people") or {}
    out = {}
    for pid, p in people.items():
        w = p.get("smplx_world")
        if not w:
            continue
        pose = np.asarray(w["pose"], dtype=float)
        if pose.ndim == 2 and pose.shape[1] == 165:
            pose = pose.reshape(len(pose), 55, 3)
        if pose.shape[1:] != (55, 3):
            raise ValueError(f"person {pid}: unexpected pose shape {pose.shape}")
        shape = np.asarray(w["shape"], dtype=float)
        betas = shape.mean(0) if shape.ndim == 2 else shape
        trans = np.asarray(w["trans"], dtype=float)
        n = min(len(pose), len(trans))
        out[int(pid)] = {"pose": pose[:n], "betas": betas[:10], "trans": trans[:n]}
    if len(out) < 2:
        raise ValueError(f"need two dancers with smplx_world, found {sorted(out)}")
    return out


PLACEHOLDER_FINGER_VALUE = 1.2092   # PromptHMR finger placeholder without hand tracking


def hand_tracking(results, people_pose_fingers):
    """True if the results carry real finger poses: results["has_hands"] unless the fingers are the constant placeholder."""
    fingers = np.concatenate([f.reshape(len(f), -1) for f in people_pose_fingers])
    placeholder = bool(np.allclose(fingers, fingers.flat[0]) and abs(float(fingers.flat[0]) - PLACEHOLDER_FINGER_VALUE) < 1e-3)
    if placeholder:
        return False
    return bool(results.get("has_hands", True))


def assign_roles(people, leader="auto"):
    """(leader_id, follower_id). auto: the taller dancer (median pelvis height = trans y) leads."""
    ids = sorted(people)
    if str(leader) not in ("auto", "1", "2"):
        raise ValueError(f"--leader must be auto, 1 or 2, got {leader!r}")
    if str(leader) in ("1", "2"):
        l = int(leader)
        if l not in people:
            raise ValueError(f"leader {l} not in {ids}")
        return l, [i for i in ids if i != l][0]
    a, b = ids[0], ids[1]
    ha, hb = np.median(people[a]["trans"][:, 1]), np.median(people[b]["trans"][:, 1])
    return (a, b) if ha >= hb else (b, a)


# ------------------------------------------------------------------ maths ------------------------------------------
def rodrigues(aa):
    aa = np.asarray(aa, dtype=float)
    th = np.linalg.norm(aa, axis=-1, keepdims=True)
    k = aa / np.maximum(th, 1e-12)
    x, y, z = k[..., 0], k[..., 1], k[..., 2]
    o = np.zeros_like(x)
    K = np.stack([o, -z, y, z, o, -x, -y, x, o], axis=-1).reshape(aa.shape[:-1] + (3, 3))
    t = th[..., None]
    return np.eye(3) + np.sin(t) * K + (1 - np.cos(t)) * (K @ K)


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


def continuous(q):
    q = q.copy()
    for f in range(1, len(q)):
        if np.dot(q[f], q[f - 1]) < 0: q[f] = -q[f]
    return q


class Smplx:
    def __init__(self, path):
        z = np.load(path, allow_pickle=True)
        self.path = path
        self.hand_mean = np.concatenate([z["hands_meanl"], z["hands_meanr"]]).reshape(30, 3).astype(float)
        self.v_template = z["v_template"].astype(float)
        self.shapedirs = z["shapedirs"].astype(float)
        self.J_regressor = z["J_regressor"].astype(float)
        self.weights = z["weights"].astype(float)
        self.faces = z["f"].astype(np.uint32)
        self.parents = z["kintree_table"][0].astype(np.int64); self.parents[0] = -1
        assert len(self.parents) == 55

    def shaped(self, betas):
        nb = len(betas)
        v = self.v_template + np.einsum("vcb,b->vc", self.shapedirs[:, :, :nb], betas)
        return v, self.J_regressor @ v

    def fk(self, local, Jr, pelvis):
        """Global rotations (N,55,3,3) and joint positions (N,55,3) for local rotations and pelvis positions."""
        N = len(local); G = np.zeros((N, 55, 3, 3)); P = np.zeros((N, 55, 3))
        for j in range(55):
            if j == 0:
                G[:, 0] = local[:, 0]; P[:, 0] = pelvis
            else:
                p = self.parents[j]
                G[:, j] = G[:, p] @ local[:, j]
                P[:, j] = P[:, p] + np.einsum("fij,j->fi", G[:, p], Jr[j] - Jr[p])
        return G, P

    def sole_heights(self, G, P, v, Jr, top, tw, frames):
        lowest = []
        for f in frames:
            vv = np.zeros_like(v)
            for k in range(4):
                jj = top[:, k]
                vv += tw[:, k:k + 1] * (np.einsum("vij,vj->vi", G[f, jj], v - Jr[jj]) + P[f, jj])
            lowest.append(float(vv[:, 1].min()))
        return lowest


def normals(v, f):
    fn = np.cross(v[f[:, 1]] - v[f[:, 0]], v[f[:, 2]] - v[f[:, 0]])
    n = np.zeros_like(v)
    for k in range(3): np.add.at(n, f[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)


class Glb:
    def __init__(self):
        self.bin = bytearray()
        self.j = {"asset": {"version": "2.0", "generator": "salsa-studio convert_prompthmr_to_salsa_glb.py"},
                  "scene": 0, "scenes": [{"name": "Scene", "nodes": []}], "nodes": [], "meshes": [],
                  "materials": [], "skins": [], "animations": [], "accessors": [], "bufferViews": [], "buffers": []}

    def view(self, data, target=None):
        while len(self.bin) % 4: self.bin.append(0)
        bv = {"buffer": 0, "byteOffset": len(self.bin), "byteLength": len(data)}
        if target: bv["target"] = target
        self.bin += data; self.j["bufferViews"].append(bv); return len(self.j["bufferViews"]) - 1

    def acc(self, arr, ctype, typ, target=None, minmax=False):
        arr = np.ascontiguousarray(arr)
        a = {"bufferView": self.view(arr.tobytes(), target), "componentType": ctype, "count": int(arr.shape[0]), "type": typ}
        if minmax:
            flat = arr.reshape(arr.shape[0], -1); a["min"] = [float(x) for x in flat.min(0)]; a["max"] = [float(x) for x in flat.max(0)]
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


# ------------------------------------------------------------------ conversion -------------------------------------
def convert(results_path, out_dir, name, title=None, leader="auto", fps=VIDEO_FPS, count_one=None,
            seconds_per_count=None, model_path=DEFAULT_MODEL, hands="auto", foot_smooth=False):
    model = Smplx(model_path)
    results = load_results(results_path)
    people = world_params(results)
    tracked = hand_tracking(results, [people[p]["pose"][:, 25:55] for p in people])
    use_tracked_hands = tracked if hands == "auto" else hands == "tracked"
    hand_mean = model.hand_mean
    lid, fid = assign_roles(people, leader)
    roles = [("Leader", lid), ("Follower", fid)]
    N = min(len(people[p]["trans"]) for _, p in roles)

    # shared world: Y up (PromptHMR world), floor at y = 0, couple centred at x = z = 0
    shaped = {p: model.shaped(people[p]["betas"]) for _, p in roles}
    local = {}
    for _, p in roles:
        pose = people[p]["pose"][:N].copy()
        if not use_tracked_hands:
            pose[:, 25:55] = hand_mean[None]   # relaxed SMPL-X mean hand pose, as in the GVHMR export
        local[p] = rodrigues(pose)
    raw_pelvis = {p: shaped[p][1][0] + people[p]["trans"][:N] for _, p in roles}
    foot_y = []
    for _, p in roles:
        _, P = model.fk(local[p], shaped[p][1], raw_pelvis[p])
        foot_y.append(P[:, FOOT_JOINTS, 1].min(1))
    floor = float(np.percentile(np.concatenate(foot_y), 5)) - 0.03
    allp = np.concatenate([raw_pelvis[p] for _, p in roles])
    shift = np.array([-allp[:, 0].mean(), -floor, -allp[:, 2].mean()])

    g = Glb(); times = (np.arange(N, dtype=np.float64) / fps).astype(np.float32)
    t_acc = g.acc(times, 5126, "SCALAR", minmax=True)
    meta_dancers = []; world_pelvis = {}; foot_smooth_reports = {}
    for role, p in roles:
        v, Jr = shaped[p]
        pelvis = raw_pelvis[p] + shift
        if foot_smooth:
            import foot_smoothing
            local[p], pelvis, fs_report = foot_smoothing.smooth_dancer(
                model, local[p], pelvis, v, Jr, fps, foot_smoothing.FootSmoothSettings(fps=fps))
            foot_smooth_reports[role] = fs_report
        world_pelvis[role] = pelvis
        G, P = model.fk(local[p], Jr, pelvis)
        first = len(g.j["nodes"])
        q = np.stack([continuous(quat(local[p][:, j])) for j in range(55)], 1).astype(np.float32)   # (N, 55, 4)
        for j in range(55):
            n = {"name": JOINT_NAMES[j], "rotation": [float(x) for x in q[0, j]]}
            n["translation"] = [float(x) for x in (pelvis[0] if j == 0 else Jr[j] - Jr[model.parents[j]])]
            g.node(n)
        for j in range(1, 55):
            g.j["nodes"][first + model.parents[j]].setdefault("children", []).append(first + j)
        ibm = np.repeat(np.eye(4, dtype=np.float32)[None], 55, 0)
        ibm[:, :3, 3] = -Jr.astype(np.float32)
        ibm_acc = g.acc(ibm.transpose(0, 2, 1).reshape(55, 16), 5126, "MAT4")
        g.j["skins"].append({"name": role + "Skin", "joints": list(range(first, first + 55)), "skeleton": first,
                             "inverseBindMatrices": ibm_acc})
        skin = len(g.j["skins"]) - 1
        W = model.weights
        top = np.argsort(-W, axis=1)[:, :4]
        tw = np.take_along_axis(W, top, 1); tw = np.clip(tw, 0, None); tw /= tw.sum(1, keepdims=True)
        lost = float((1 - np.take_along_axis(W, top, 1).sum(1)).max())
        faces = model.faces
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
        samplers = [{"input": t_acc, "output": g.acc(pelvis.astype(np.float32), 5126, "VEC3"), "interpolation": "LINEAR"}]
        channels = [{"sampler": 0, "target": {"node": first, "path": "translation"}}]
        for j in range(55):
            samplers.append({"input": t_acc, "output": g.acc(q[:, j], 5126, "VEC4"), "interpolation": "LINEAR"})
            channels.append({"sampler": len(samplers) - 1, "target": {"node": first + j, "path": "rotation"}})
        g.j["animations"].append({"name": role + "Capture", "samplers": samplers, "channels": channels})
        soles = model.sole_heights(G, P, v, Jr, top, tw, range(0, N, 5))
        meta_dancers.append({"role": role, "person": f"person_{p}", "animation": role + "Capture", "joints": 55,
                             "animatedJoints": 55,
                             "betas": [round(float(b), 4) for b in people[p]["betas"]],
                             "maxSkinWeightDroppedByTop4": round(lost, 4),
                             "soleHeightMetres": {"min": round(min(soles), 3), "median": round(float(np.median(soles)), 3),
                                                  "max": round(max(soles), 3)},
                             "headJointMedianMetres": round(float(np.median(P[:, 15, 1])), 3),
                             "pelvisMedianMetres": round(float(np.median(pelvis[:, 1])), 3),
                             "pelvisStart": [round(float(x), 4) for x in pelvis[0]]})
    os.makedirs(out_dir, exist_ok=True)
    out_glb = os.path.join(out_dir, name + ".glb")
    g.write(out_glb)
    gap = np.linalg.norm((world_pelvis["Leader"] - world_pelvis["Follower"])[:, [0, 2]], axis=1)
    cam = results.get("camera_world") or {}
    fwd = None
    if "Rwc" in cam:
        fwd = [round(float(x), 4) for x in np.asarray(cam["Rwc"])[0] @ np.array([0.0, 0.0, 1.0])]
    meta = {"name": (title or name) + " on SMPL-X Neutral", "asset": os.path.basename(out_glb), "source": "prompthmr",
            "input": os.path.abspath(results_path), "model": model_path, "vertices": int(len(model.v_template)),
            "triangles": int(len(model.faces)), "joints": 55, "animatedBodyAndFingerJoints": 55, "frames": int(N), "fps": fps,
            "durationSeconds": round((N - 1) / fps, 4), "countOneSeconds": count_one, "secondsPerCount": seconds_per_count,
            "coordinateSystem": "glTF: Y up, metres, video camera looks along -Z, floor at y = 0, couple centred at x = z = 0 (as salsa_basic_gvhmr_capture.glb)",
            "floorShiftMetres": round(floor, 4), "firstCameraForwardInWorld": fwd,
            "fingerPose": {"source": "PromptHMR tracked hands" if use_tracked_hands else "SMPL-X mean (relaxed) hand pose, fixed rest rotation as in the GVHMR export",
                           "promptHmrHasHands": bool(results.get("has_hands", False)), "mode": hands},
            "leaderAssignment": {"method": "forced" if str(leader) in ("1", "2") else "taller dancer (median pelvis height)",
                                 "leader": f"person_{lid}", "follower": f"person_{fid}"},
            "dancers": meta_dancers,
            "partnerDistanceMetres": {"start": round(float(gap[0]), 3), "median": round(float(np.median(gap)), 3),
                                      "min": round(float(gap.min()), 3), "max": round(float(gap.max()), 3)},
            "notes": "PromptHMR SMPL-X world parameters; linear blend skinning without pose correctives; top-4 weights; "
                     "jaw, eyes and 30 finger joints animated from the PromptHMR pose; per-dancer mean betas."}
    if foot_smooth:
        meta["footSmoothing"] = {"enabled": True, "method": "One-Euro + stance detection + analytical two-bone Foot-IK",
                                 "dancers": foot_smooth_reports}
    out_meta = os.path.join(out_dir, name + ".meta.json")
    json.dump(meta, open(out_meta, "w"), indent=2)
    print("EXPORTED", out_glb, os.path.getsize(out_glb), "leader", lid, "follower", fid, "trackedHands", use_tracked_hands,
          json.dumps([{k: d[k] for k in ("role", "person", "soleHeightMetres", "pelvisStart")} for d in meta_dancers]))
    return out_glb, out_meta


def _float_or_none(s):
    return None if s is None or str(s).lower() == "none" else float(s)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("results"); ap.add_argument("out_dir")
    ap.add_argument("--name", required=True); ap.add_argument("--title")
    ap.add_argument("--leader", default="auto", choices=["auto", "1", "2"])
    ap.add_argument("--fps", type=float, default=VIDEO_FPS)
    ap.add_argument("--count-one", default=None); ap.add_argument("--seconds-per-count", default=None)
    ap.add_argument("--model", default=DEFAULT_MODEL)
    ap.add_argument("--hands", default="auto", choices=["auto", "mean", "tracked"])
    ap.add_argument("--foot-smooth", dest="foot_smooth", action="store_true", default=False,
                    help="smooth feet and plant stance feet with two-bone Foot-IK (default: off)")
    ap.add_argument("--no-foot-smooth", dest="foot_smooth", action="store_false",
                    help="keep the existing conversion (default)")
    a = ap.parse_args(argv)
    convert(a.results, a.out_dir, a.name, a.title, a.leader, a.fps, _float_or_none(a.count_one),
            _float_or_none(a.seconds_per_count), a.model, a.hands, a.foot_smooth)


if __name__ == "__main__":
    main()
