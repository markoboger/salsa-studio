"""Clothed SMPL-X Neutral salsa couple: Blender-modelled, skinned garments on the GVHMR SMPL-X capture GLB.

Input : salsa_basic_gvhmr_smplx.glb (build_body_model_glbs.py; Leader / Follower, 55-joint SMPL-X skins,
        LeaderBody / FollowerBody, clips LeaderCapture / FollowerCapture, 340 frames at 30000/1001 fps).
Output: salsa_basic_gvhmr_smplx_clothed.glb (+ .blend for inspection, + preview PNGs).

Rig compatibility: the input rig is NOT round-tripped through Blender's glTF importer/exporter (that re-orients bones
and re-bakes rest rotations). Instead the script
  1. rebuilds both bodies in Blender straight from the GLB data (mesh, 55 vertex groups, armature at the exact joint
     rest positions taken from the inverse bind matrices),
  2. models the garments in the bind (T-)pose from the body surface (offset along vertex normals, generated flared
     skirt, extruded shirt collar), skins them with DATA_TRANSFER (VGROUP_WEIGHTS, POLYINTERP_NEAREST) from the body,
     normalises, limits to 4 weights, smooths the skirt weights, adds Solidify thickness and an Armature modifier,
  3. appends the garments as extra SkinnedMeshes to a byte-exact copy of the input glTF, bound to the SAME skin
     (same 55 joint nodes, same inverse bind matrices, same animations). Bone names, hierarchy, bind pose and clips
     are therefore identical to the input; only body materials (skin PBR) change and garment meshes/materials are added.

Usage: blender --background --python tools/mocap/build_clothed_smplx_glb.py -- [SRC_GLB] [OUT_GLB]
"""
import bpy, bmesh, json, math, os, struct, sys
import numpy as np
from mathutils import Vector

argv = sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else []
SRC = argv[0] if len(argv) > 0 else "/Volumes/ORICO/rgb-mocap-prototype/output/salsa_basic_gvhmr_smplx.glb"
OUT = argv[1] if len(argv) > 1 else SRC.replace(".glb", "_clothed.glb")
BLEND = OUT.replace(".glb", ".blend")
ROLES = ["Leader", "Follower"]

# ---------------------------------------------------------------- glTF reading / writing (plain numpy) -------------
def load_glb(p):
    d = open(p, "rb").read()
    magic, ver, total = struct.unpack_from("<4sII", d, 0); assert magic == b"glTF" and ver == 2
    jl, jt = struct.unpack_from("<I4s", d, 12); j = json.loads(d[20:20 + jl])
    bl, bt = struct.unpack_from("<I4s", d, 20 + jl); assert bt == b"BIN\x00"
    return j, bytearray(d[28 + jl:28 + jl + bl])
CT = {5126: np.float32, 5125: np.uint32, 5123: np.uint16, 5121: np.uint8}
NC = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4, "MAT4": 16}
def read_acc(j, b, i):
    a = j["accessors"][i]; bv = j["bufferViews"][a["bufferView"]]
    dt = np.dtype(CT[a["componentType"]]); n = NC[a["type"]]
    assert not bv.get("byteStride") or bv["byteStride"] == dt.itemsize * n
    off = bv.get("byteOffset", 0) + a.get("byteOffset", 0)
    arr = np.frombuffer(bytes(b[off:off + a["count"] * n * dt.itemsize]), dtype=dt)
    return arr.reshape(a["count"], n) if n > 1 else arr
def add_view(j, b, data, target=None):
    while len(b) % 4: b.append(0)
    bv = {"buffer": 0, "byteOffset": len(b), "byteLength": len(data)}
    if target: bv["target"] = target
    b += data; j["bufferViews"].append(bv); return len(j["bufferViews"]) - 1
def add_acc(j, b, arr, ctype, typ, target=None, minmax=False):
    arr = np.ascontiguousarray(arr)
    a = {"bufferView": add_view(j, b, arr.tobytes(), target), "componentType": ctype, "count": int(arr.shape[0]), "type": typ}
    if minmax:
        flat = arr.reshape(arr.shape[0], -1); a["min"] = [float(x) for x in flat.min(0)]; a["max"] = [float(x) for x in flat.max(0)]
    j["accessors"].append(a); return len(j["accessors"]) - 1
def write_glb(j, b, path):
    while len(b) % 4: b.append(0)
    j["buffers"] = [{"byteLength": len(b)}]
    js = json.dumps(j, separators=(",", ":")).encode()
    while len(js) % 4: js += b" "
    with open(path, "wb") as f:
        f.write(struct.pack("<4sII", b"glTF", 2, 12 + 8 + len(js) + 8 + len(b)))
        f.write(struct.pack("<I4s", len(js), b"JSON")); f.write(js)
        f.write(struct.pack("<I4s", len(b), b"BIN\x00")); f.write(bytes(b))

def vnormals(v, f):
    fn = np.cross(v[f[:, 1]] - v[f[:, 0]], v[f[:, 2]] - v[f[:, 0]]); n = np.zeros_like(v)
    for k in range(3): np.add.at(n, f[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)

G, BIN = load_glb(SRC)
SRC_JSON_NODES = json.dumps(G["nodes"]); SRC_SKINS = json.dumps(G["skins"]); SRC_ANIMS = json.dumps(G["animations"])

# ---------------------------------------------------------------- PBR materials (linear glTF factors) --------------
MATS = {
    "LeaderSkin":    dict(color=(0.72, 0.45, 0.33, 1.0), rough=0.65, metal=0.0, double=False),
    "FollowerSkin":  dict(color=(0.75, 0.48, 0.37, 1.0), rough=0.65, metal=0.0, double=False),
    "LeaderShirt":   dict(color=(0.92, 0.92, 0.90, 1.0), rough=0.78, metal=0.0, double=False),
    "LeaderPants":   dict(color=(0.04, 0.04, 0.045, 1.0), rough=0.82, metal=0.0, double=False),
    "LeaderShoes":   dict(color=(0.025, 0.025, 0.027, 1.0), rough=0.30, metal=0.0, double=False),   # polished black leather
    "FollowerDress": dict(color=(0.72, 0.06, 0.09, 1.0), rough=0.68, metal=0.0, double=True),
    "FollowerShoes": dict(color=(0.62, 0.40, 0.18, 1.0), rough=0.32, metal=0.45, double=True),    # gold satin Latin sandals (as in the video)
}
def blender_material(name):
    m = bpy.data.materials.get(name) or bpy.data.materials.new(name); s = MATS[name]
    m.use_nodes = True; p = m.node_tree.nodes.get("Principled BSDF")
    if p:
        p.inputs["Base Color"].default_value = s["color"]; p.inputs["Roughness"].default_value = s["rough"]
        p.inputs["Metallic"].default_value = s["metal"]
    m.diffuse_color = s["color"]; m.roughness = s["rough"]; m.use_backface_culling = not s["double"]
    return m

# ---------------------------------------------------------------- scene -------------------------------------------
bpy.ops.wm.read_factory_settings(use_empty=True)
scene = bpy.context.scene
coll = scene.collection
def activate(ob):
    for o in bpy.context.view_layer.objects: o.select_set(False)
    bpy.context.view_layer.objects.active = ob; ob.select_set(True)

def node_index(name): return next(i for i, n in enumerate(G["nodes"]) if n.get("name") == name)
report = {"source": SRC, "output": OUT, "blender": bpy.app.version_string, "dancers": {}}
garments_out = []   # (role, name, verts, normals, faces, joints4, weights4)

for di, role in enumerate(ROLES):
    body_node = G["nodes"][node_index(role + "Body")]
    skin = G["skins"][body_node["skin"]]; prim = G["meshes"][body_node["mesh"]]["primitives"][0]
    names = [G["nodes"][k]["name"] for k in skin["joints"]]; nj = len(names); assert nj == 55, nj
    jidx = {n: i for i, n in enumerate(names)}
    parent = [-1] * nj
    for i, k in enumerate(skin["joints"]):
        for c in G["nodes"][k].get("children", []):
            if c in skin["joints"]: parent[skin["joints"].index(c)] = i
    ibm = read_acc(G, BIN, skin["inverseBindMatrices"]).reshape(-1, 4, 4).transpose(0, 2, 1)
    assert np.abs(ibm[:, :3, :3] - np.eye(3)).max() < 1e-6, "bind rotations expected identity"
    Jr = -ibm[:, :3, 3].astype(float)                                      # joint rest positions (mesh space)
    V = read_acc(G, BIN, prim["attributes"]["POSITION"]).astype(float)
    F = read_acc(G, BIN, prim["indices"]).reshape(-1, 3).astype(np.int64)
    JI = read_acc(G, BIN, prim["attributes"]["JOINTS_0"]).astype(np.int64)
    WI = read_acc(G, BIN, prim["attributes"]["WEIGHTS_0"]).astype(float)
    W = np.zeros((len(V), nj)); np.add.at(W, (np.repeat(np.arange(len(V)), 4), JI.reshape(-1)), WI.reshape(-1))
    N = vnormals(V, F)
    def ws(ns): return W[:, [jidx[n] for n in ns]].sum(1)
    hands = ws([n for n in names if n.startswith("LeftHand") or n.startswith("RightHand")])
    head = ws(["Head", "Jaw", "LeftEye", "RightEye"]); neck = ws(["Neck"])
    arms = ws(["LeftArm", "RightArm", "LeftForeArm", "RightForeArm"])
    legs = ws(["LeftUpLeg", "RightUpLeg", "LeftLeg", "RightLeg", "LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase"])
    feet = ws(["LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase"])
    yH, yN, yK = Jr[jidx["Hips"], 1], Jr[jidx["Neck"], 1], Jr[jidx["LeftLeg"], 1]
    yA = 0.5 * (Jr[jidx["LeftFoot"], 1] + Jr[jidx["RightFoot"], 1])
    xW = 0.5 * (abs(Jr[jidx["LeftHand"], 0]) + abs(Jr[jidx["RightHand"], 0]))
    nx, nz = Jr[jidx["Neck"], 0], Jr[jidx["Neck"], 2]
    cx, cz = Jr[jidx["Hips"], 0], Jr[jidx["Hips"], 2]
    footmin = V[feet > 0.5, 1].min()
    x, y, z = V[:, 0], V[:, 1], V[:, 2]
    dims = {k: round(float(v), 4) for k, v in dict(hipsY=yH, neckY=yN, kneeY=yK, ankleY=yA, wristX=xW, footMinY=footmin,
                                                  minY=y.min(), maxY=y.max()).items()}

    # --- armature at the exact SMPL-X rest joints (identity bind rotations) ---
    arm_data = bpy.data.armatures.new(role + "Armature"); arm = bpy.data.objects.new(role, arm_data); coll.objects.link(arm)
    arm.rotation_euler = (math.pi / 2, 0, 0); arm.location = (1.1 * di, 0, 0)        # Y-up glTF -> Z-up view only
    activate(arm); bpy.ops.object.mode_set(mode="EDIT")
    for i, n in enumerate(names):
        eb = arm_data.edit_bones.new(n); eb.head = Vector(Jr[i])
        kids = [c for c in range(nj) if parent[c] == i]
        d = (np.mean(Jr[kids], 0) - Jr[i]) if kids else (Jr[i] - Jr[parent[i]]) * 0.6
        if np.linalg.norm(d) < 0.01: d = np.array([0, 0.03, 0])
        eb.tail = Vector(Jr[i] + d)
    for i, n in enumerate(names):
        if parent[i] >= 0: arm_data.edit_bones[n].parent = arm_data.edit_bones[names[parent[i]]]
    bpy.ops.object.mode_set(mode="OBJECT")

    def make_obj(name, verts, faces, mat):
        me = bpy.data.meshes.new(name); me.from_pydata([tuple(p) for p in verts], [], [tuple(int(i) for i in f) for f in faces]); me.update()
        me.polygons.foreach_set("use_smooth", [True] * len(me.polygons))
        ob = bpy.data.objects.new(name, me); coll.objects.link(ob); ob.parent = arm
        me.materials.append(blender_material(mat)); return ob

    body = make_obj(role + "Body", V, F, role + "Skin")
    for n in names: body.vertex_groups.new(name=n)
    for vi in range(len(V)):
        for k in range(4):
            if WI[vi, k] > 0: body.vertex_groups[int(JI[vi, k])].add([vi], float(WI[vi, k]), "ADD")
    am = body.modifiers.new("Armature", "ARMATURE"); am.object = arm

    def submesh(fmask, off, snaps=()):
        """Body faces -> garment surface offset along the body normals. snaps: (select(p), axis, target(p)) rules that
        put the open boundary vertices (hem, neckline, cuffs) exactly on a smooth cut line instead of a triangle zig-zag."""
        f = F[fmask]; used = np.unique(f); remap = -np.ones(len(V), np.int64); remap[used] = np.arange(len(used))
        gf = remap[f]; off = np.broadcast_to(np.asarray(off, float), (len(V),))[used]; gv = V[used] + N[used] * off[:, None]
        e = np.sort(np.concatenate([gf[:, [0, 1]], gf[:, [1, 2]], gf[:, [2, 0]]]), 1)
        ue, cnt = np.unique(e, axis=0, return_counts=True); bnd = np.zeros(len(gv), bool); bnd[ue[cnt == 1].ravel()] = True
        p = V[used]
        for sel, axis, target in snaps:
            m = bnd & sel(p); gv[m, axis] = target(p[m])
        return gv, gf, used

    def cut(ob, planes):
        """Clean straight hems/cuffs: bisect the garment surface and drop everything on the +normal side of each plane."""
        bm = bmesh.new(); bm.from_mesh(ob.data)
        for co, no in planes:
            bmesh.ops.bisect_plane(bm, geom=bm.verts[:] + bm.edges[:] + bm.faces[:], plane_co=Vector(co), plane_no=Vector(no),
                                   clear_outer=True, dist=1e-5)
        bm.to_mesh(ob.data); bm.free(); ob.data.polygons.foreach_set("use_smooth", [True] * len(ob.data.polygons)); ob.data.update()

    from mathutils.kdtree import KDTree
    body_kd = KDTree(len(V))
    for i_, q_ in enumerate(V): body_kd.insert(Vector(q_), i_)
    body_kd.balance()
    def push_out(ob, min_off):
        """Anti-clipping: every garment vertex at least min_off outside the nearest body vertex (along its normal)."""
        me = ob.data; moved = 0
        for v in me.vertices:
            _, bi, _ = body_kd.find(v.co); b = Vector(V[bi]); n = Vector(N[bi]); h = (v.co - b).dot(n)
            if h < min_off: v.co += n * (min_off - h); moved += 1
        me.update(); return moved

    def skin_garment(ob, smooth=0, legs_to_thighs=False, moves=None):
        for n in names: ob.vertex_groups.new(name=n)
        m = ob.modifiers.new("WeightTransfer", "DATA_TRANSFER"); m.object = body
        m.use_vert_data = True; m.data_types_verts = {"VGROUP_WEIGHTS"}; m.vert_mapping = "POLYINTERP_NEAREST"
        m.layers_vgroup_select_src = "ALL"; m.layers_vgroup_select_dst = "NAME"
        activate(ob); bpy.ops.object.modifier_apply(modifier=m.name)
        if legs_to_thighs:
            moves = {"LeftLeg": "LeftUpLeg", "RightLeg": "RightUpLeg", "LeftFoot": "LeftUpLeg", "RightFoot": "RightUpLeg",
                     "LeftToeBase": "LeftUpLeg", "RightToeBase": "RightUpLeg"}
        if moves:            # re-assign the weight of some bones to others (e.g. shoes: shin -> foot)
            for v in ob.data.vertices:
                for g in list(v.groups):
                    src = ob.vertex_groups[g.group].name
                    if src in moves and g.weight > 0:
                        ob.vertex_groups[moves[src]].add([v.index], g.weight, "ADD"); ob.vertex_groups[src].remove([v.index])
        bpy.ops.object.vertex_group_normalize_all(group_select_mode="ALL", lock_active=False)
        if smooth:
            bpy.ops.object.mode_set(mode="EDIT"); bpy.ops.mesh.select_all(action="SELECT")
            bpy.ops.object.vertex_group_smooth(group_select_mode="ALL", factor=0.5, repeat=smooth)
            bpy.ops.object.mode_set(mode="OBJECT")
        bpy.ops.object.vertex_group_limit_total(group_select_mode="ALL", limit=4)
        bpy.ops.object.vertex_group_normalize_all(group_select_mode="ALL", lock_active=False)

    def finish(ob, thickness=0.002):
        activate(ob)
        if thickness:
            s = ob.modifiers.new("Solidify", "SOLIDIFY"); s.thickness = thickness; s.offset = -1.0
            s.use_even_offset = False; s.use_rim = True; s.use_quality_normals = True; s.thickness_clamp = 1.0
            bpy.ops.object.modifier_apply(modifier=s.name)
        a = ob.modifiers.new("Armature", "ARMATURE"); a.object = arm
        me = ob.data; me.update()
        nv = len(me.vertices); co = np.zeros(nv * 3); me.vertices.foreach_get("co", co); co = co.reshape(-1, 3)
        no = np.array([vn.vector[:] for vn in me.vertex_normals])
        me.calc_loop_triangles(); tri = np.zeros(len(me.loop_triangles) * 3, np.int64)
        me.loop_triangles.foreach_get("vertices", tri)
        from mathutils.kdtree import KDTree
        kd = KDTree(len(V))
        for i_, q_ in enumerate(V): kd.insert(Vector(q_), i_)
        kd.balance(); dist = np.array([kd.find(Vector(c_))[2] for c_ in co])
        J4 = np.zeros((nv, 4), np.uint16); W4 = np.zeros((nv, 4), np.float32); unskinned = 0
        for v in me.vertices:
            gs = sorted(((g.weight, jidx[ob.vertex_groups[g.group].name]) for g in v.groups if g.weight > 1e-6), reverse=True)[:4]
            tot = sum(w for w, _ in gs)
            if tot <= 0: unskinned += 1; continue
            for k, (w, jj) in enumerate(gs): J4[v.index, k] = jj; W4[v.index, k] = w / tot
        garments_out.append((role, ob.name, co.astype(np.float32), no.astype(np.float32), tri.reshape(-1, 3).astype(np.uint32), J4, W4))
        return {"vertices": nv, "triangles": len(tri) // 3, "unskinnedVertices": unskinned,
                "maxInfluences": int((W4 > 0).sum(1).max()), "restDistToBodyMm": {"min": round(float(dist.min()) * 1000, 1), "median": round(float(np.median(dist)) * 1000, 1), "max": round(float(dist.max()) * 1000, 1)}, "material": ob.data.materials[0].name}

    info = {"dims": dims, "garments": {}}
    if role == "Leader":
        # white dress shirt: torso + arms down to the wrists, collar band extruded from the neckline
        frontn = np.clip((z - nz) / 0.06, 0, 1)                    # 0 at the back of the neck, 1 at the throat
        collar_y = yN + 0.06 - 0.02 * frontn
        vm = (y > yH - 0.03) & (head < 0.3) & (hands < 0.3) & (legs < 0.5) & (np.abs(x) < xW) \
             & ((y < collar_y) | (np.abs(x - nx) > 0.12))
        off = 0.005 + 0.004 * np.clip((y - (yN - 0.01)) / 0.03, 0, 1) * (np.abs(x - nx) < 0.12)   # collar band stands off
        sv, sf, _ = submesh(vm[F].all(1), off, snaps=[
            (lambda p: (np.abs(p[:, 0] - nx) < 0.12) & (p[:, 1] > yN - 0.03), 1, lambda p: yN + 0.06 - 0.02 * np.clip((p[:, 2] - nz) / 0.06, 0, 1)),])
        shirt = make_obj("LeaderShirt", sv, sf, "LeaderShirt")
        cut(shirt, [((0, yH + 0.01, 0), (0, -1, 0)), ((xW - 0.03, 0, 0), (1, 0, 0)), ((-(xW - 0.03), 0, 0), (-1, 0, 0))])
        info["collarTopY"] = round(float(yN + 0.06), 3)
        info["shirtPushedVerts"] = push_out(shirt, 0.004)
        skin_garment(shirt); info["garments"]["LeaderShirt"] = finish(shirt)
        # black trousers: waist (over the shirt hem) to the ankles
        vm = (y < yH + 0.10) & (y > yA - 0.03) & (hands < 0.1) & (arms < 0.1)
        pv, pf, _ = submesh(vm[F].all(1), 0.009)
        pants = make_obj("LeaderPants", pv, pf, "LeaderPants"); cut(pants, [((0, yH + 0.06, 0), (0, 1, 0)), ((0, yA + 0.005, 0), (0, -1, 0))])
        info["pantsPushedVerts"] = push_out(pants, 0.007); skin_garment(pants); info["garments"]["LeaderPants"] = finish(pants)
    else:
        # red salsa dress: fitted bodice (scoop neckline, shoulder straps) + generated gravity-draped A-line skirt, joined
        scoop = np.where(z > nz, 0.05 * np.exp(-((x - nx) / 0.08) ** 2), 0.0)
        vm = (y > yH - 0.02) & (y < yN - 0.045 - scoop) & (arms < 0.35) & (neck < 0.3) & (head < 0.05) & (hands < 0.1) & (legs < 0.4)
        def neckline(p): return yN - 0.045 - np.where(p[:, 2] > nz, 0.05 * np.exp(-((p[:, 0] - nx) / 0.08) ** 2), 0.0)
        bv, bf, _ = submesh(vm[F].all(1), 0.005, snaps=[
            (lambda p: p[:, 1] > yH + 0.15, 1, neckline),
            (lambda p: p[:, 1] < yH + 0.05, 1, lambda p: np.full(len(p), yH - 0.02))])
        bodice = make_obj("FollowerDress", bv, bf, "FollowerDress"); skin_garment(bodice)
        # skirt: gravity-draped A-line. Fitted to the body from the waist down to the widest hip/seat ring, below that it
        # falls straight down with one small, equal A-line flare all round (no extra forward/radial flare), level hem at
        # knee length (every ring is horizontal), soft vertical folds.
        yTop, yHem = yH + 0.07, yK + 0.05; NT, NR = 96, 30
        cand = (hands < 0.1) & (arms < 0.1) & (head < 0.05)
        ang = np.arctan2(z - cz, x - cx); rad = np.hypot(x - cx, z - cz)
        bins = ((ang + math.pi) / (2 * math.pi) * NT).astype(int) % NT
        th = (np.arange(NT) + 0.5) / NT * 2 * math.pi - math.pi
        ys = np.linspace(yTop, yHem, NR); env = np.zeros((NR, NT))
        for k, yy in enumerate(ys):
            m = cand & (np.abs(y - yy) < 0.02); e = np.zeros(NT); np.maximum.at(e, bins[m], rad[m])
            e = np.max([np.roll(e, s) for s in (-2, -1, 0, 1, 2)], 0)
            if (e == 0).any(): e[e == 0] = np.median(e[e > 0])
            env[k] = e
        env = np.mean([np.roll(env, s, 1) for s in range(-3, 4)], 0)
        upper = ys > yH - 0.12
        kHip = int(np.argmax(np.where(upper, env.mean(1), -1)))                 # widest ring around hips / seat
        yHip = ys[kHip]
        fitted = np.maximum.accumulate(env, 0) + 0.009                           # waist -> hip ring: follows the body
        drop = np.clip((yHip - ys) / (yHip - yHem), 0, 1)                         # 0 at the hip ring, 1 at the hem
        # below the hip ring every vertical panel is a STRAIGHT line down to the hem (gravity drape): the gentlest slope
        # that clears thighs/knees (+1 cm) and gives at least a 3.5 cm A-line flare at the hem
        below = ys < yHip
        # hip ring wide enough that thighs/knees below never force a steep (forward-pitching) panel
        rHip = np.maximum(fitted[kHip], env[below].max(0) + 0.010 - 0.02)
        rHip = np.mean([np.roll(rHip, s, 0) for s in range(-3, 4)], 0)
        need = (env[below] + 0.010 - rHip[None, :]) / (yHip - ys[below])[:, None]
        slope = np.maximum(need.max(0), 0.035 / (yHip - yHem))
        slope = np.mean([np.roll(slope, s, 0) for s in range(-3, 4)], 0)
        ease = np.clip((yTop - ys) / (yTop - yHip), 0, 1)[:, None] ** 2           # waist -> hip ring: ease into rHip
        upper_r = fitted + np.clip(rHip - fitted[kHip], 0, None)[None, :] * ease
        r = np.where((ys >= yHip)[:, None], upper_r, rHip[None, :] + slope[None, :] * (yHip - ys)[:, None])
        info["skirtHemFlareCm"] = {"min": round(float((slope * (yHip - yHem)).min()) * 100, 1), "max": round(float((slope * (yHip - yHem)).max()) * 100, 1),
                                   "front": round(float(slope[np.argmin(np.abs(th - math.pi / 2))] * (yHip - yHem)) * 100, 1)}
        r = np.mean([np.roll(r, s, 1) for s in range(-2, 3)], 0)
        r *= 1 + (0.012 * drop)[:, None] * np.sin(12 * th)[None, :]              # soft vertical folds
        r = np.maximum(r, env + 0.010)                                           # never inside the body / thighs
        sk_v = np.stack([cx + r * np.cos(th)[None], np.repeat(ys[:, None], NT, 1), cz + r * np.sin(th)[None]], -1).reshape(-1, 3)
        sk_f = [(k * NT + i, k * NT + (i + 1) % NT, (k + 1) * NT + (i + 1) % NT, (k + 1) * NT + i) for k in range(NR - 1) for i in range(NT)]
        skirt = make_obj("FollowerSkirt", sk_v, sk_f, "FollowerDress")
        bm = bmesh.new(); bm.from_mesh(skirt.data); bm.normal_update()
        outward = sum((f.normal.x * (f.calc_center_median().x - cx) + f.normal.z * (f.calc_center_median().z - cz)) for f in bm.faces)
        if outward < 0: bmesh.ops.reverse_faces(bm, faces=bm.faces[:])
        bm.to_mesh(skirt.data); bm.free(); info["skirtPushedVerts"] = push_out(skirt, 0.006)
        skin_garment(skirt)                       # DATA_TRANSFER from the body (kept for the fitted waist band) ...
        # ... then rebalanced: Hips carries the drape; LeftUpLeg/RightUpLeg only a moderate share on the outer thigh sides
        # (plus a small front share over each leg against knee poke-through); no shin/foot influence at all.
        me = skirt.data; nvs = len(me.vertices)
        Wt = np.zeros((nvs, nj)); co = np.array([v.co[:] for v in me.vertices])
        for v in me.vertices:
            for g in v.groups: Wt[v.index, jidx[skirt.vertex_groups[g.group].name]] = g.weight
        for nm in ("LeftLeg", "RightLeg", "LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase"): Wt[:, jidx[nm]] = 0
        iH, iL, iR = jidx["Hips"], jidx["LeftUpLeg"], jidx["RightUpLeg"]
        for i_ in (iL, iR):                                                       # cap thigh share in the waist band
            ex = np.clip(Wt[:, i_] - 0.15, 0, None); Wt[:, i_] -= ex; Wt[:, iH] += ex
        Wt /= np.maximum(Wt.sum(1, keepdims=True), 1e-9)
        a_ = np.arctan2(co[:, 2] - cz, co[:, 0] - cx)
        sideL = np.clip(np.cos(a_), 0, 1) ** 2; sideR = np.clip(-np.cos(a_), 0, 1) ** 2   # SMPL-X left = +x
        front = np.clip(np.sin(a_), 0, 1)
        lx = 0.5 + 0.5 * np.tanh((co[:, 0] - cx) / 0.04)
        d_ = np.clip((yH - co[:, 1]) / (yH - yHem), 0, 1); ramp = d_ * d_ * (3 - 2 * d_)
        wl = ramp * (0.28 * sideL + 0.08 * front * lx); wr = ramp * (0.28 * sideR + 0.08 * front * (1 - lx))
        An = np.zeros_like(Wt); An[:, iH] = 1 - wl - wr; An[:, iL] = wl; An[:, iR] = wr
        alpha = np.clip((co[:, 1] - (yH - 0.02)) / (yTop - (yH - 0.02)), 0, 1)[:, None]   # 1 at the waist, 0 at the hip joints
        Wf = alpha * Wt + (1 - alpha) * An
        for vg in skirt.vertex_groups: vg.remove(list(range(nvs)))
        for jj in np.nonzero(Wf.max(0) > 1e-6)[0]:
            vg = skirt.vertex_groups[names[jj]]
            for vi in np.nonzero(Wf[:, jj] > 1e-6)[0]: vg.add([int(vi)], float(Wf[vi, jj]), "REPLACE")
        activate(skirt)
        bpy.ops.object.mode_set(mode="EDIT"); bpy.ops.mesh.select_all(action="SELECT")
        bpy.ops.object.vertex_group_smooth(group_select_mode="ALL", factor=0.5, repeat=10)
        bpy.ops.object.mode_set(mode="OBJECT")
        bpy.ops.object.vertex_group_limit_total(group_select_mode="ALL", limit=4)
        bpy.ops.object.vertex_group_normalize_all(group_select_mode="ALL", lock_active=False)
        hem = co[:, 1] < yHem + 0.01
        def mean_w(jn, sel): return round(float(np.mean([skirt.vertex_groups[jn].weight(int(i)) if any(g.group == skirt.vertex_groups[jn].index for g in me.vertices[int(i)].groups) else 0.0 for i in np.nonzero(sel)[0]])), 3)
        frontHem = hem & (np.sin(a_) > 0.8); sideHem = hem & (np.abs(np.cos(a_)) > 0.8)
        info["skirtWeights"] = {"frontHemHips": mean_w("Hips", frontHem), "frontHemUpLegL+R": round(mean_w("LeftUpLeg", frontHem) + mean_w("RightUpLeg", frontHem), 3),
                                "sideHemHips": mean_w("Hips", sideHem), "sideHemUpLegL+R": round(mean_w("LeftUpLeg", sideHem) + mean_w("RightUpLeg", sideHem), 3),
                                "maxShinFootWeight": max(mean_w(nm, hem) for nm in ("LeftLeg", "RightLeg", "LeftFoot", "RightFoot"))}
        info["skirt"] = {"topY": round(float(yTop), 3), "hipRingY": round(float(yHip), 3), "hemY": round(float(yHem), 3),
                         "hemRadiusMin": round(float(r[-1].min()), 3), "hemRadiusMax": round(float(r[-1].max()), 3), "length": round(float(yTop - yHem), 3)}
        activate(bodice); skirt.select_set(True); bpy.context.view_layer.objects.active = bodice; bpy.ops.object.join()
        info["garments"]["FollowerDress"] = finish(bodice)
    # ---- dance shoes -------------------------------------------------------------------------------------------
    def bm_from(vs, fs):
        bm = bmesh.new(); vv = [bm.verts.new(Vector(p_)) for p_ in vs]
        for f_ in fs:
            try: bm.faces.new([vv[int(i_)] for i_ in f_])
            except ValueError: pass
        return bm
    def bm_cut(bm, planes):
        for co_, no_ in planes:
            bmesh.ops.bisect_plane(bm, geom=bm.verts[:] + bm.edges[:] + bm.faces[:], plane_co=Vector(co_), plane_no=Vector(no_),
                                   clear_outer=True, dist=1e-6)
        for v in [v for v in bm.verts if not v.link_faces]: bm.verts.remove(v)
    def bm_take(bm, acc_v, acc_f):
        base = len(acc_v); idx = {v: i_ for i_, v in enumerate(bm.verts)}
        acc_v += [v.co[:] for v in bm.verts]; acc_f += [[base + idx[v] for v in f_.verts] for f_ in bm.faces]; n_ = len(bm.faces); bm.free(); return n_
    def surface_piece(vmask, off, planes, acc_v, acc_f):
        fm = vmask[F].all(1)
        if not fm.any(): return 0
        gv, gf, _ = submesh(fm, off); bm = bm_from(gv, gf); bm_cut(bm, planes); return bm_take(bm, acc_v, acc_f)
    def hull2d(pts):
        pts = sorted(set(map(tuple, np.round(pts, 6))))
        def cross(o, a, b): return (a[0] - o[0]) * (b[1] - o[1]) - (a[1] - o[1]) * (b[0] - o[0])
        lo, up = [], []
        for p_ in pts:
            while len(lo) >= 2 and cross(lo[-2], lo[-1], p_) <= 0: lo.pop()
            lo.append(p_)
        for p_ in reversed(pts):
            while len(up) >= 2 and cross(up[-2], up[-1], p_) <= 0: up.pop()
            up.append(p_)
        return np.array(lo[:-1] + up[:-1])
    def resample(poly, n=48):   # closed polygon -> n points evenly spaced along its perimeter (smooth outline)
        P_ = np.vstack([poly, poly[:1]]); seg = np.linalg.norm(np.diff(P_, axis=0), axis=1); s_ = np.concatenate([[0], np.cumsum(seg)])
        t_ = np.linspace(0, s_[-1], n, endpoint=False)
        Q = np.stack([np.interp(t_, s_, P_[:, 0]), np.interp(t_, s_, P_[:, 1])], 1)
        for _ in range(2): Q = (np.roll(Q, 1, 0) + 2 * Q + np.roll(Q, -1, 0)) / 4
        return Q
    def prism(outline, y_top, y_bot, acc_v, acc_f, scale_bot=1.0, shift_bot=(0.0, 0.0)):
        c_ = outline.mean(0); bm = bmesh.new()
        top = [bm.verts.new((p_[0], y_top, p_[1])) for p_ in outline]
        bot = [bm.verts.new((c_[0] + (p_[0] - c_[0]) * scale_bot + shift_bot[0], y_bot, c_[1] + (p_[1] - c_[1]) * scale_bot + shift_bot[1])) for p_ in outline]
        n_ = len(outline)
        for i_ in range(n_): bm.faces.new([top[i_], top[(i_ + 1) % n_], bot[(i_ + 1) % n_], bot[i_]])
        bm.faces.new(top); bm.faces.new(bot[::-1])
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces[:])
        bmesh.ops.triangulate(bm, faces=[f_ for f_ in bm.faces if len(f_.verts) > 4])
        return bm_take(bm, acc_v, acc_f)
    def superellipse(cx_, cz_, ax, az, n=28, p=2.6):
        t_ = np.linspace(0, 2 * math.pi, n, endpoint=False); c_, s_ = np.cos(t_), np.sin(t_)
        return np.stack([cx_ + ax * np.sign(c_) * np.abs(c_) ** (2 / p), cz_ + az * np.sign(s_) * np.abs(s_) ** (2 / p)], 1)

    top_surf = (N[:, 1] > -0.35) & (y > footmin + 0.003)       # upper of the foot, not the sole
    acc_v, acc_f = [], []; shoe_info = {}
    for side in (1, -1):
        sd = (x - cx) * side > 0
        fm_ = (y < footmin + 0.09) & (legs > 0.5) & sd
        P = V[fm_]; zh, zt = P[:, 2].min(), P[:, 2].max(); L = zt - zh
        xh = P[P[:, 2] < zh + 0.12 * L, 0].mean()                              # heel centre line
        xt = P[P[:, 2] > zt - 0.25 * L, 0].mean()                              # toe-box centre line
        sole2d = resample(hull2d(V[sd & (legs > 0.5) & (y < footmin + 0.012)][:, [0, 2]]))
        if role == "Leader":
            # sleek closed dress shoe: tight hull of the foot below a low collar, 3 mm off the foot, tapered & slightly
            # elongated rounded toe, low-cut collar at footmin + 5.8 cm, 6 mm leather sole and a low block heel (only 7 mm
            # below the sole: the captured foot is flat on the floor, a taller heel would sink into it)
            hm = (y < footmin + 0.075) & (legs > 0.5) & sd
            bm = bmesh.new()
            for q in V[hm]: bm.verts.new(Vector(q))
            bmesh.ops.convex_hull(bm, input=bm.verts[:])
            for v in [v for v in bm.verts if not v.link_faces]: bm.verts.remove(v)
            for _ in range(2):
                bmesh.ops.subdivide_edges(bm, edges=[e for e in bm.edges if e.calc_length() > 0.014], cuts=1, use_grid_fill=True)
            bmesh.ops.triangulate(bm, faces=bm.faces[:]); bm.normal_update()
            for v in bm.verts: v.co += v.normal * 0.003
            for v in bm.verts:
                s_ = (v.co.z - (zh + 0.62 * L)) / (0.38 * L)
                if s_ > 0:
                    s_ = min(s_, 1.2); v.co.x = xt + (v.co.x - xt) * (1 - 0.07 * s_ ** 2); v.co.z += 0.008 * s_ ** 2
                    pass
            bm_cut(bm, [((0, footmin + 0.058, 0), (0, 1, 0))])
            foot2d = np.array([(v.co.x, v.co.z) for v in bm.verts if v.co.y < footmin + 0.006])
            bm_take(bm, acc_v, acc_f)
            ol = resample(hull2d(foot2d)); c_ = ol.mean(0); ol = c_ + (ol - c_) * 1.025          # sole = the upper's footprint
            prism(ol, footmin - 0.0005, footmin - 0.0065, acc_v, acc_f, scale_bot=0.995)
            zb = ol[:, 1].min(); back = ol[ol[:, 1] < zb + 0.05]; hw = np.ptp(back[:, 0]); az = 0.10 * L
            prism(superellipse(back[:, 0].mean(), zb + az + 0.002, 0.40 * hw, az), footmin - 0.006, footmin - 0.013, acc_v, acc_f, scale_bot=0.93)
            shoe_info[side] = {"footLength": round(float(L), 3), "collarY": round(float(footmin + 0.058), 3), "heelBottomY": round(float(footmin - 0.013), 3)}
        else:
            # gold satin Latin sandal (as in the video): thin sole, slim flared heel under the heel, open toe with a toe
            # strap, crossed instep straps, closed heel counter, back strap and a delicate ankle strap
            off = 0.0025
            ol = sole2d.copy(); c_ = ol.mean(0); ol = c_ + (ol - c_) * 1.02
            prism(ol, footmin - 0.0015, footmin - 0.005, acc_v, acc_f)
            prism(superellipse(xh, zh + 0.09 * L, 0.014, 0.016, p=2.2), footmin - 0.0045, footmin - 0.0105, acc_v, acc_f, scale_bot=0.45, shift_bot=(0, 0.004))
            pieces = {}
            pieces["toe"] = surface_piece(top_surf & sd & (y < footmin + 0.06) & (z > zt - 0.075), off,
                                          [((0, 0, zt - 0.033), (0, 0, 1)), ((0, 0, zt - 0.052), (0, 0, -1))], acc_v, acc_f)
            z0 = zh + 0.60 * L; xm = P[np.abs(P[:, 2] - z0) < 0.02, 0].mean()
            for a_deg in (38, -38):
                a = math.radians(a_deg); n_ = np.array([-math.sin(a), 0, math.cos(a)]); p0 = np.array([xm, 0, z0])
                pieces["instep%+d" % a_deg] = surface_piece(top_surf & sd & (y < footmin + 0.08) & (np.abs((V - p0) @ n_) < 0.02), off,
                                              [(tuple(p0 + n_ * 0.006), tuple(n_)), (tuple(p0 - n_ * 0.006), tuple(-n_))], acc_v, acc_f)
            pieces["heelCounter"] = surface_piece(top_surf & sd & (z < zh + 0.25 * L) & (y < footmin + 0.07), off,
                                                  [((0, 0, zh + 0.17 * L), (0, 0, 1)), ((0, footmin + 0.048, 0), (0, 1, 0))], acc_v, acc_f)
            pieces["backStrap"] = surface_piece(sd & (legs > 0.5) & (np.abs(x - xh) < 0.02) & (z < zh + 0.3 * L) & (y > footmin + 0.03) & (y < yA + 0.03), off,
                                                [((xh + 0.0065, 0, 0), (1, 0, 0)), ((xh - 0.0065, 0, 0), (-1, 0, 0)), ((0, yA + 0.014, 0), (0, 1, 0)),
                                                 ((0, footmin + 0.042, 0), (0, -1, 0)), ((0, 0, zh + 0.14 * L), (0, 0, 1))], acc_v, acc_f)
            pieces["ankle"] = surface_piece(sd & (legs > 0.5) & (y > yA - 0.01) & (y < yA + 0.03), off,
                                            [((0, yA + 0.016, 0), (0, 1, 0)), ((0, yA + 0.005, 0), (0, -1, 0))], acc_v, acc_f)
            shoe_info[side] = {"footLength": round(float(L), 3), "strapFaces": pieces, "heelTipY": round(float(footmin - 0.0105), 3)}
    info["shoes"] = {("left" if k > 0 else "right"): v for k, v in shoe_info.items()}
    shoes = make_obj(role + "Shoes", acc_v, acc_f, role + "Shoes")
    skin_garment(shoes, moves={"LeftLeg": "LeftFoot", "RightLeg": "RightFoot"})
    info["garments"][role + "Shoes"] = finish(shoes, thickness=0.002 if role == "Leader" else 0.0015)
    report["dancers"][role] = info

bpy.ops.wm.save_as_mainfile(filepath=BLEND)

# ---------------------------------------------------------------- write the clothed GLB ---------------------------
G["asset"]["generator"] = "salsa-studio build_clothed_smplx_glb.py (Blender %s) on %s" % (bpy.app.version_string, os.path.basename(SRC))
mat_index = {}
for role in ROLES:   # body materials -> skin PBR
    bn = G["nodes"][node_index(role + "Body")]; mi = G["meshes"][bn["mesh"]]["primitives"][0]["material"]
    s = MATS[role + "Skin"]
    G["materials"][mi] = {"name": role + "Skin", "pbrMetallicRoughness": {"baseColorFactor": list(s["color"]), "metallicFactor": s["metal"],
                          "roughnessFactor": s["rough"]}, "doubleSided": False}
def material(name):
    if name not in mat_index:
        s = MATS[name]
        G["materials"].append({"name": name, "pbrMetallicRoughness": {"baseColorFactor": list(s["color"]), "metallicFactor": s["metal"],
                               "roughnessFactor": s["rough"]}, "doubleSided": s["double"]})
        mat_index[name] = len(G["materials"]) - 1
    return mat_index[name]
for role, name, co, no, tri, J4, W4 in garments_out:
    bn = G["nodes"][node_index(role + "Body")]; root = node_index(role)
    prim = {"attributes": {"POSITION": add_acc(G, BIN, co, 5126, "VEC3", 34962, minmax=True),
                           "NORMAL": add_acc(G, BIN, no, 5126, "VEC3", 34962),
                           "JOINTS_0": add_acc(G, BIN, J4, 5123, "VEC4", 34962),
                           "WEIGHTS_0": add_acc(G, BIN, W4, 5126, "VEC4", 34962)},
            "indices": add_acc(G, BIN, tri.reshape(-1), 5125, "SCALAR", 34963), "material": material(name), "mode": 4}
    G["meshes"].append({"name": name, "primitives": [prim]})
    G["nodes"].append({"name": name, "mesh": len(G["meshes"]) - 1, "skin": bn["skin"]})
    G["nodes"][root]["children"].append(len(G["nodes"]) - 1)
# compatibility guard: original joint nodes, skins and animations untouched
src_nodes = json.loads(SRC_JSON_NODES)
for i, n in enumerate(src_nodes):
    if "mesh" in n or n.get("name") in ROLES: continue
    assert G["nodes"][i] == n, ("joint node changed", i)
assert json.dumps(G["skins"]) == SRC_SKINS and json.dumps(G["animations"]) == SRC_ANIMS
write_glb(G, BIN, OUT)
report["outputBytes"] = os.path.getsize(OUT); report["blend"] = BLEND

# ---------------------------------------------------------------- preview renders (bind pose) ----------------------
try:
    scene.render.engine = "BLENDER_WORKBENCH"; scene.display.shading.light = "STUDIO"
    scene.display.shading.color_type = "MATERIAL"; scene.display.shading.show_shadows = True
    scene.render.resolution_x, scene.render.resolution_y = 1600, 1000
    world = bpy.data.worlds.new("W"); scene.world = world
    cam = bpy.data.objects.new("Cam", bpy.data.cameras.new("Cam")); coll.objects.link(cam); scene.camera = cam
    cam.data.type = "ORTHO"; cam.data.ortho_scale = 3.3
    for tag, loc, rot in (("front", (0.55, -6, -0.5), (math.pi / 2, 0, 0)), ("back", (0.55, 6, -0.5), (math.pi / 2, 0, math.pi)),
                          ("side", (-6, 0, -0.5), (math.pi / 2, 0, -math.pi / 2))):
        cam.location = loc; cam.rotation_euler = rot
        scene.render.filepath = OUT.replace(".glb", "_preview_%s.png" % tag); bpy.ops.render.render(write_still=True)
    report["previews"] = [OUT.replace(".glb", "_preview_%s.png" % t) for t in ("front", "back", "side")]
    # close-ups: shoes and skirt of each dancer (3/4 front and side), via a Track-To camera
    target = bpy.data.objects.new("Target", None); coll.objects.link(target)
    tc = cam.constraints.new("TRACK_TO"); tc.target = target; tc.track_axis = "TRACK_NEGATIVE_Z"; tc.up_axis = "UP_Y"
    scene.render.resolution_x, scene.render.resolution_y = 1200, 800
    for di_, role_ in enumerate(ROLES):
        arm_ = bpy.data.objects[role_]; dd = report["dancers"][role_]["dims"]
        for tag, (dx, dy), zt_, sc in (("shoes34", (0.9, -1.4), dd["footMinY"] + 0.05, 0.75), ("shoesside", (2.0, 0.0), dd["footMinY"] + 0.05, 0.75),
                                       ("skirtside", (2.0, 0.0), dd["kneeY"] + 0.25, 1.4)):
            if tag == "skirtside" and role_ != "Follower": continue
            target.location = (arm_.location.x, 0.0, zt_)
            cam.location = (arm_.location.x + dx, dy, zt_ + 0.25); cam.data.ortho_scale = sc
            f_ = OUT.replace(".glb", "_preview_%s_%s.png" % (role_.lower(), tag)); scene.render.filepath = f_
            bpy.ops.render.render(write_still=True); report["previews"].append(f_)
except Exception as e:
    report["previewError"] = repr(e)
print("CLOTHED_REPORT " + json.dumps(report))
