#!/usr/bin/env python3
"""Extracts the GVHMR Basic Step capture as a seamless 8-count motion profile for the Scala 3 DSL (pure Python).

Reads the animated SMPL-X Neutral GLB (salsa_basic_gvhmr_smplx.glb: clips LeaderCapture / FollowerCapture, 340 frames,
the 22 body joints animated, joint bind rotations identity, Hips translation in the shared world: floor y = 0, camera
looking along -Z, leader facing +x like Salsa Studio's closed position) and the calibrated beat (count 1 at 1.161 s,
0.3111 s per count, 192.8 BPM) and writes modules/engine/src/main/scala/salsa/engine/VideoBasicStepCapture.scala:

- Folding: every frame of the four full bars (counts 0 .. 32 after the first count 1) is mapped onto its 8-count phase
  and the profile is sampled at SAMPLES_PER_COUNT samples per count with a circular Gaussian kernel (sigma in counts),
  so the profile is periodic by construction (count 8 runs seamlessly into count 1). Quaternions are averaged
  sign-aligned and renormalised; the couple's slow travel over the clip (linear drift of each dancer's feet midpoint) is
  removed first.
- Dancer frame: each dancer gets a capture placement (anchor = mean feet midpoint over the cycle, yaw = circular mean
  pelvis heading, Three.js rotation.y convention) in Salsa Studio world coordinates; the root and the pelvis rotation
  are stored in that dancer frame (x = left, y = up, z = forward), the root lowered by the dancer's floor offset so the
  planted soles sit at y = 0.
- Foot placements: for each count 1..8 and foot, the ankle's floor position (dancer frame) where that foot is most
  still within the count's slot, the foot yaw (ankle -> toe, + towards the dancer's left), whether it is planted and
  the weight on the right foot (pelvis projected onto the left -> right ankle line) and the heel lift (ankle height
  above a flat foot). A foot that is in transit for the whole slot (faster than STILL everywhere in it) gets the
  position where it last stood before the count (not planted on that count).

Usage: python3 tools/mocap/extract_gvhmr_dsl_motion.py [GLB] [OUT_SCALA] [--beat BEAT_JSON]
"""
import json, math, os, struct, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
args = [a for a in sys.argv[1:]]
opts = {}
if "--beat" in args:
    i = args.index("--beat"); opts["beat"] = args[i + 1]; del args[i:i + 2]
GLB = args[0] if len(args) > 0 else "/Volumes/ORICO/rgb-mocap-prototype/output/salsa_basic_gvhmr_smplx.glb"
OUT = args[1] if len(args) > 1 else os.path.join(ROOT, "modules/engine/src/main/scala/salsa/engine/VideoBasicStepCapture.scala")
BEAT = opts.get("beat", os.path.join(os.path.dirname(GLB), "salsa_basic_gvhmr_beat.json"))

COUNT_ONE, SEC_PER_COUNT = 1.161, 0.3111
if os.path.exists(BEAT):
    bj = json.load(open(BEAT))
    COUNT_ONE, SEC_PER_COUNT = bj["firstCountAt"], bj["secondsPerCount"]
BARS = 4
SAMPLES_PER_COUNT = 8
SAMPLES = 8 * SAMPLES_PER_COUNT
SIGMA = 0.15           # counts
STILL = 0.15           # m per count: a foot slower than this is planted
BODY = 22              # animated joints 0..21
L_ANKLE, R_ANKLE, L_TOE, R_TOE = 7, 8, 10, 11

# ---------------------------------------------------------------- quaternion / vector helpers (x, y, z, w; Three.js)
def qmul(a, b):
    ax, ay, az, aw = a; bx, by, bz, bw = b
    return (aw * bx + ax * bw + ay * bz - az * by, aw * by - ax * bz + ay * bw + az * bx,
            aw * bz + ax * by - ay * bx + az * bw, aw * bw - ax * bx - ay * by - az * bz)
def qconj(q): return (-q[0], -q[1], -q[2], q[3])
def qnorm(q):
    n = math.sqrt(sum(c * c for c in q)); return tuple(c / n for c in q)
def qrot(q, v):
    ux, uy, uz, w = q
    tx = 2 * (uy * v[2] - uz * v[1]); ty = 2 * (uz * v[0] - ux * v[2]); tz = 2 * (ux * v[1] - uy * v[0])
    return (v[0] + w * tx + (uy * tz - uz * ty), v[1] + w * ty + (uz * tx - ux * tz), v[2] + w * tz + (ux * ty - uy * tx))
def qyaw(a): return (0.0, math.sin(a / 2), 0.0, math.cos(a / 2))
def vadd(a, b): return tuple(x + y for x, y in zip(a, b))
def vsub(a, b): return tuple(x - y for x, y in zip(a, b))
def vmul(a, k): return tuple(x * k for x in a)
def qavg(qs, ws):
    ref = qs[0]; acc = [0.0] * 4
    for q, w in zip(qs, ws):
        s = 1.0 if sum(a * b for a, b in zip(q, ref)) >= 0 else -1.0
        for k in range(4): acc[k] += s * w * q[k]
    return qnorm(acc)

# ---------------------------------------------------------------- GLB reading
blob = open(GLB, "rb").read()
jlen = struct.unpack("<I", blob[12:16])[0]
gltf = json.loads(blob[20:20 + jlen])
bin_off = 20 + jlen + 8
COMP = {5126: ("f", 4)}
NCOMP = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4, "MAT4": 16}
def accessor(i):
    a = gltf["accessors"][i]; bv = gltf["bufferViews"][a["bufferView"]]
    fmt, size = COMP[a["componentType"]]; n = NCOMP[a["type"]]
    start = bin_off + bv.get("byteOffset", 0) + a.get("byteOffset", 0)
    stride = bv.get("byteStride", size * n)
    return [struct.unpack_from("<" + fmt * n, blob, start + k * stride) for k in range(a["count"])]

nodes = gltf["nodes"]
def find_root(name): return next(i for i, n in enumerate(nodes) if n.get("name") == name)

def dancer_data(role):
    root_node = nodes[find_root(role)]
    hips = next(c for c in root_node["children"] if nodes[c].get("name") == "Hips")
    mesh_node = next(c for c in root_node["children"] if "mesh" in nodes[c])
    # joints in skin order (the 55 SMPL-X joints, SmplxNeutral order)
    skin = gltf["skins"][nodes[mesh_node]["skin"]]
    joints = skin["joints"]; assert len(joints) == 55 and joints[0] == hips
    parent = {}
    for i, n in enumerate(nodes):
        for c in n.get("children", []): parent[c] = i
    parents = [joints.index(parent[j]) if parent.get(j) in joints else -1 for j in joints]
    offsets = [tuple(nodes[j].get("translation", (0, 0, 0))) for j in joints]
    static = [tuple(nodes[j].get("rotation", (0, 0, 0, 1))) for j in joints]
    prim = gltf["meshes"][nodes[mesh_node]["mesh"]]["primitives"][0]
    sole_bind_y = gltf["accessors"][prim["attributes"]["POSITION"]]["min"][1]
    # bind positions (body space) from the offsets: Hips bind = inverse bind matrix translation
    ibm = accessor(skin["inverseBindMatrices"])
    bind = [(-m[12], -m[13], -m[14]) for m in ibm]
    anim = next(a for a in gltf["animations"] if a["name"] == role + "Capture")
    times = None; rot = {}; trans = None
    for ch in anim["channels"]:
        s = anim["samplers"][ch["sampler"]]
        t = [v[0] for v in accessor(s["input"])]; times = times or t
        vals = accessor(s["output"])
        j = joints.index(ch["target"]["node"])
        if ch["target"]["path"] == "rotation": rot[j] = vals
        else: trans = vals
    assert sorted(rot) == list(range(BODY)), sorted(rot)
    frames = []
    for f in range(len(times)):
        local = [rot[j][f] if j in rot else static[j] for j in range(55)]
        frames.append((tuple(trans[f]), local))
    return dict(role=role, parents=parents, offsets=offsets, static=static, times=times, frames=frames,
                ankle_height=(bind[L_ANKLE][1] + bind[R_ANKLE][1]) / 2 - sole_bind_y, bind=bind)

def fk(d, root, local, upto=BODY):
    pos = [None] * upto; wr = [None] * upto
    for i in range(upto):
        p = d["parents"][i]
        if p < 0: pos[i] = root; wr[i] = local[i]
        else:
            pos[i] = vadd(pos[p], qrot(wr[p], d["offsets"][i])); wr[i] = qmul(wr[p], local[i])
    return pos, wr

def heading(q):
    f = qrot(q, (0, 0, 1)); return math.atan2(f[0], f[2])

def extract(role):
    d = dancer_data(role)
    phases = [(t - COUNT_ONE) / SEC_PER_COUNT for t in d["times"]]
    use = [f for f, ph in enumerate(phases) if 0 <= ph < 8 * BARS]
    # drift of the feet midpoint (linear in phase), removed from the root
    mids = []
    for f in use:
        pos, _ = fk(d, *d["frames"][f])
        mids.append(vmul(vadd(pos[L_ANKLE], pos[R_ANKLE]), 0.5))
    n = len(use); mp = sum(phases[f] for f in use) / n
    drift = []
    for k in (0, 2):
        my = sum(m[k] for m in mids) / n
        cov = sum((phases[f] - mp) * (m[k] - my) for f, m in zip(use, mids)); var = sum((phases[f] - mp) ** 2 for f in use)
        drift.append(cov / var)
    drift_v = (drift[0], 0.0, drift[1])
    def corrected_root(f): return vsub(d["frames"][f][0], vmul(drift_v, phases[f] - mp))
    # fold onto the 8-count cycle
    samples = []
    for j in range(SAMPLES):
        pj = j / SAMPLES_PER_COUNT
        fs, ws = [], []
        for f in use:
            dd = ((phases[f] % 8) - pj + 4) % 8 - 4
            if abs(dd) < 4 * SIGMA:
                fs.append(f); ws.append(math.exp(-dd * dd / (2 * SIGMA * SIGMA)))
        wsum = sum(ws)
        root = [0.0, 0.0, 0.0]
        for f, w in zip(fs, ws):
            r = corrected_root(f)
            for k in range(3): root[k] += w * r[k] / wsum
        local = [qavg([d["frames"][f][1][i] for f in fs], ws) if i < BODY else d["static"][i] for i in range(55)]
        samples.append((tuple(root), local))
    # capture placement: mean feet midpoint, circular mean pelvis heading
    sx = sz = 0.0; hx = hz = 0.0
    for root, local in samples:
        pos, _ = fk(d, root, local)
        m = vmul(vadd(pos[L_ANKLE], pos[R_ANKLE]), 0.5); sx += m[0]; sz += m[2]
        h = heading(local[0]); hx += math.sin(h); hz += math.cos(h)
    anchor = (sx / SAMPLES, 0.0, sz / SAMPLES); yaw = math.atan2(hx, hz)
    unyaw = qyaw(-yaw)
    loc = []
    for root, local in samples:
        r = qrot(unyaw, vsub(root, anchor))
        loc.append((r, [qnorm(qmul(unyaw, local[0]))] + local[1:]))
    # floor offset: planted soles at y = 0 (ankle-based sole estimate of the lower foot)
    soles = []
    for root, local in loc:
        pos, _ = fk(d, root, local)
        soles.append(min(pos[L_ANKLE][1], pos[R_ANKLE][1]) - d["ankle_height"])
    floor = sorted(soles)[len(soles) // 2]
    loc = [((r[0], r[1] - floor, r[2]), local) for r, local in loc]
    # per-sample ankle/toe positions and weight on the right foot
    feet = []; weights = []
    for root, local in loc:
        pos, _ = fk(d, root, local)
        la, ra = pos[L_ANKLE], pos[R_ANKLE]
        seg = (ra[0] - la[0], ra[2] - la[2]); s2 = seg[0] ** 2 + seg[1] ** 2
        t = ((root[0] - la[0]) * seg[0] + (root[2] - la[2]) * seg[1]) / s2 if s2 > 1e-9 else 0.5
        weights.append(min(1.0, max(0.0, t)))
        feet.append({"L": (la, pos[L_TOE]), "R": (ra, pos[R_TOE])})
    def speed(j, ft):
        a = feet[(j - 1) % SAMPLES][ft][0]; b = feet[(j + 1) % SAMPLES][ft][0]
        return math.hypot(b[0] - a[0], b[2] - a[2]) / (2 / SAMPLES_PER_COUNT)   # m per count
    placements = []
    for c in range(8):
        for ft in ("L", "R"):
            window = range(c * SAMPLES_PER_COUNT, (c + 1) * SAMPLES_PER_COUNT)
            j = min(window, key=lambda k: speed(k, ft))
            if speed(j, ft) > STILL:   # in transit all slot long: where it last stood before the count
                k = c * SAMPLES_PER_COUNT
                for back in range(SAMPLES):
                    if speed((k - back) % SAMPLES, ft) < STILL: j = (k - back) % SAMPLES; break
            ankle, toe = feet[j][ft]
            fy = math.atan2(toe[0] - ankle[0], toe[2] - ankle[2])
            planted = min(speed(k, ft) for k in window) < STILL
            lift = max(0.0, ankle[1] - d["ankle_height"])
            placements.append(dict(count=c + 1, foot=ft, x=ankle[0], z=ankle[2], yaw=fy, planted=planted,
                                   weight=weights[c * SAMPLES_PER_COUNT], phase=j / SAMPLES_PER_COUNT,
                                   speed=speed(j, ft), lift=lift))
    return dict(role=role, anchor=anchor, yaw=yaw, floor=floor, drift=drift_v, samples=loc, weights=weights,
                placements=placements, frames=len(use), static=d["static"])

def f5(x): return ("%.5f" % x).rstrip("0").rstrip(".") if abs(x) > 5e-6 else "0"

def scala_dancer(e):
    name = e["role"]
    rows = []
    for (r, local), w in zip(e["samples"], e["weights"]):
        nums = [r[0], r[1], r[2], w] + [c for q in local[:BODY] for c in q]
        rows.append('      "' + ",".join(f5(x) for x in nums) + '"')
    pls = []
    for p in e["placements"]:
        pls.append("      VideoFootPlacement(%d, Foot.%s, %s, %s, %s, planted = %s, weightOnRight = %s, phase = %s, heelLift = %s)" % (
            p["count"], "Left" if p["foot"] == "L" else "Right", f5(p["x"]), f5(p["z"]), f5(p["yaw"]),
            "true" if p["planted"] else "false", f5(p["weight"]), f5(p["phase"]), f5(p["lift"])))
    return """  val %s: VideoCaptureProfile = VideoCaptureProfile(
    role = "%s",
    placement = Placement(Vec2(%s, %s), %s),
    floorOffset = %s,
    driftPerCount = Vec2(%s, %s),
    framesUsed = %d,
    samples = VideoCaptureProfile.parse(Vector(
%s
    )),
    footPlacements = Vector(
%s
    )
  )
""" % (name, name, f5(e["anchor"][0]), f5(e["anchor"][2]), f5(e["yaw"]), f5(e["floor"]), f5(e["drift"][0]),
       f5(e["drift"][2]), e["frames"], ",\n".join(rows), ",\n".join(pls))

leader, follower = extract("Leader"), extract("Follower")
src = """package salsa.engine

import salsa.dsl.{Foot, Placement, Vec2}

// GENERATED by tools/mocap/extract_gvhmr_dsl_motion.py from %s
// (count 1 at %.3f s, %.4f s per count, %d bars folded, %d samples per count, sigma %.2f counts). Do not edit by hand:
// edit the foot placements through VideoBasicStep's DSL instead, or re-run the script.

/** The GVHMR Basic Step capture as a seamless 8-count cycle for both dancers (see VideoCaptureProfile). */
object VideoBasicStepCapture:
  val CountOneSeconds: Double = %s
  val SecondsPerCount: Double = %s
  val SamplesPerCount: Int = %d

%s
%s""" % (os.path.basename(GLB), COUNT_ONE, SEC_PER_COUNT, BARS, SAMPLES_PER_COUNT, SIGMA, f5(COUNT_ONE),
         f5(SEC_PER_COUNT), SAMPLES_PER_COUNT, scala_dancer(leader), scala_dancer(follower))
open(OUT, "w").write(src)

summary = {}
for e in (leader, follower):
    summary[e["role"]] = dict(anchor=[round(e["anchor"][0], 4), round(e["anchor"][2], 4)], yawDeg=round(math.degrees(e["yaw"]), 1),
        floor=round(e["floor"], 4), driftPerCount=[round(e["drift"][0], 4), round(e["drift"][2], 4)], frames=e["frames"],
        placements=[(p["count"], p["foot"], round(p["x"], 3), round(p["z"], 3), round(math.degrees(p["yaw"]), 1),
                     p["planted"], round(p["weight"], 2), p["phase"], round(p["speed"], 3), round(p["lift"], 3)) for p in e["placements"]])
print(json.dumps(summary))
print("wrote", OUT, os.path.getsize(OUT), "bytes")
