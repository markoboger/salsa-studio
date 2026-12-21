"""Add measured Latin dance shoe heels and clothed-shoe floor calibration to a clothed SMPL-X GLB.

Measures each dancer's stance-frame heel-vs-forefoot elevation directly from the posed FlowHMR
capture, replaces the tiny flat-shoe heels inside LeaderShoes and FollowerShoes with properly
proportioned Latin dance heels rigidly skinned to LeftFoot / RightFoot (never LeftToeBase /
RightToeBase), and calibrates each dancer's vertical floor offset on the actual heeled shoe
meshes so both forefoot and heel sit cleanly on y = 0 during stance frames.

Preserves exact mesh/node names (LeaderShoes, FollowerShoes), skin bindings, joint hierarchy,
and heel-to-toe symmetry so frontend shoe-mesh PCA footprint detection stays unaffected.

Usage:
  python3 tools/mocap/add_dance_heels.py SRC_GLB [OUT_GLB] [--follower-heel auto|0.028] [--leader-heel auto|0.010]
"""
from __future__ import annotations

import json
import math
import os
import struct
import sys
from typing import Any

import numpy as np

CT = {5126: np.float32, 5125: np.uint32, 5123: np.uint16, 5121: np.uint8}
NC = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4, "MAT4": 16}

HEEL_BOUNDS = {
    "Follower": (0.015, 0.075),  # 1.5 cm - 7.5 cm slender Latin dance heel
    "Leader": (0.008, 0.035),    # 0.8 cm - 3.5 cm men's Latin block heel
}


def load_glb(path: str) -> tuple[dict[str, Any], bytearray]:
    data = open(path, "rb").read()
    magic, ver, _ = struct.unpack_from("<4sII", data, 0)
    if magic != b"glTF" or ver != 2:
        raise ValueError(f"Not a glTF 2.0 binary: {path}")
    jl, jt = struct.unpack_from("<I4s", data, 12)
    if jt != b"JSON":
        raise ValueError(f"Missing JSON chunk in {path}")
    gltf = json.loads(data[20 : 20 + jl])
    bl, bt = struct.unpack_from("<I4s", data, 20 + jl)
    if bt != b"BIN\x00":
        raise ValueError(f"Missing BIN chunk in {path}")
    return gltf, bytearray(data[28 + jl : 28 + jl + bl])


def write_glb(gltf: dict[str, Any], bin_buf: bytearray, path: str) -> None:
    while len(bin_buf) % 4:
        bin_buf.append(0)
    gltf["buffers"] = [{"byteLength": len(bin_buf)}]
    js = json.dumps(gltf, separators=(",", ":")).encode("utf-8")
    while len(js) % 4:
        js += b" "
    total = 12 + 8 + len(js) + 8 + len(bin_buf)
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    with open(path, "wb") as f:
        f.write(struct.pack("<4sII", b"glTF", 2, total))
        f.write(struct.pack("<I4s", len(js), b"JSON"))
        f.write(js)
        f.write(struct.pack("<I4s", len(bin_buf), b"BIN\x00"))
        f.write(bytes(bin_buf))


def read_accessor(gltf: dict[str, Any], bin_buf: bytearray | bytes, idx: int) -> np.ndarray:
    acc = gltf["accessors"][idx]
    bv = gltf["bufferViews"][acc["bufferView"]]
    dt = np.dtype(CT[acc["componentType"]])
    n = NC[acc["type"]]
    off = bv.get("byteOffset", 0) + acc.get("byteOffset", 0)
    raw = bytes(bin_buf[off : off + acc["count"] * n * dt.itemsize])
    arr = np.frombuffer(raw, dtype=dt).copy()
    return arr.reshape(acc["count"], n) if n > 1 else arr


def append_accessor(
    gltf: dict[str, Any],
    bin_buf: bytearray,
    arr: np.ndarray,
    ctype: int,
    typ: str,
    target: int | None = None,
    minmax: bool = False,
) -> int:
    arr = np.ascontiguousarray(arr)
    while len(bin_buf) % 4:
        bin_buf.append(0)
    bv: dict[str, Any] = {"buffer": 0, "byteOffset": len(bin_buf), "byteLength": len(arr.tobytes())}
    if target is not None:
        bv["target"] = target
    bin_buf += arr.tobytes()
    gltf["bufferViews"].append(bv)
    acc: dict[str, Any] = {
        "bufferView": len(gltf["bufferViews"]) - 1,
        "componentType": ctype,
        "count": int(arr.shape[0]),
        "type": typ,
    }
    if minmax:
        flat = arr.reshape(arr.shape[0], -1)
        acc["min"] = [float(x) for x in flat.min(axis=0)]
        acc["max"] = [float(x) for x in flat.max(axis=0)]
    gltf["accessors"].append(acc)
    return len(gltf["accessors"]) - 1


def quat_to_rotmat(q: np.ndarray) -> np.ndarray:
    """Convert [x, y, z, w] quaternions (..., 4) to (..., 3, 3) rotation matrices."""
    x, y, z, w = q[..., 0], q[..., 1], q[..., 2], q[..., 3]
    R = np.empty(q.shape[:-1] + (3, 3), dtype=float)
    R[..., 0, 0] = 1 - 2 * (y * y + z * z)
    R[..., 0, 1] = 2 * (x * y - z * w)
    R[..., 0, 2] = 2 * (x * z + y * w)
    R[..., 1, 0] = 2 * (x * y + z * w)
    R[..., 1, 1] = 1 - 2 * (x * x + z * z)
    R[..., 1, 2] = 2 * (y * z - x * w)
    R[..., 2, 0] = 2 * (x * z - y * w)
    R[..., 2, 1] = 2 * (y * z + x * w)
    R[..., 2, 2] = 1 - 2 * (x * x + y * y)
    return R


def compute_normals(verts: np.ndarray, faces: np.ndarray) -> np.ndarray:
    fn = np.cross(verts[faces[:, 1]] - verts[faces[:, 0]], verts[faces[:, 2]] - verts[faces[:, 0]])
    n = np.zeros_like(verts, dtype=float)
    for k in range(3):
        np.add.at(n, faces[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)


def superellipse_ring(cx: float, cz: float, ax: float, az: float, n: int = 24, p: float = 2.4) -> np.ndarray:
    t = np.linspace(0.0, 2.0 * math.pi, n, endpoint=False)
    c, s = np.cos(t), np.sin(t)
    xs = cx + ax * np.sign(c) * (np.abs(c) ** (2.0 / p))
    zs = cz + az * np.sign(s) * (np.abs(s) ** (2.0 / p))
    return np.stack([xs, zs], axis=1)


def loft_closed_rings(rings_xyz: list[np.ndarray]) -> tuple[np.ndarray, np.ndarray]:
    """Loft a sequence of closed 3D rings (top -> bottom) into a watertight outward-facing mesh.

    Duplicate cap rings so side walls and flat ground-contact caps get crisp shading.
    """
    n_rings = len(rings_xyz)
    n_seg = len(rings_xyz[0])
    verts_list = [r.astype(float) for r in rings_xyz]
    faces_list: list[list[int]] = []

    # Side walls: rings are ordered CCW in (x, z) (increasing angle from +x toward +z),
    # so with y decreasing from ring r to ring r+1, outward normal is (r, i) -> (r, i+1) -> (r+1, i+1)
    # Wait: in right-handed Y-up, cross((+z), (-y)) = (-x), wait let's check at t=0 (x=cx+ax, z=cz):
    # tangent along +i is (0, 0, +1); tangent down to r+1 is (0, -1, 0).
    # cross(down, +i) = cross((0,-1,0), (0,0,1)) = (-1, 0, 0) inward!
    # cross(+i, down) = cross((0,0,1), (0,-1,0)) = (+1, 0, 0) OUTWARD!
    for r in range(n_rings - 1):
        base0 = r * n_seg
        base1 = (r + 1) * n_seg
        for i in range(n_seg):
            j = (i + 1) % n_seg
            faces_list.append([base0 + i, base0 + j, base1 + j])
            faces_list.append([base0 + i, base1 + j, base1 + i])

    # Top cap (outward normal +Y): cross((0,0,1), (-1,0,0)) = (0, -1, 0); we want +Y -> reverse winding
    top_center_idx = n_rings * n_seg
    top_ring_base = top_center_idx + 1
    top_ring = rings_xyz[0].astype(float)
    top_center = top_ring.mean(axis=0, keepdims=True)
    verts_list.append(top_center)
    verts_list.append(top_ring)
    for i in range(n_seg):
        j = (i + 1) % n_seg
        faces_list.append([top_center_idx, top_ring_base + j, top_ring_base + i])

    # Bottom cap (outward normal -Y, flat ground contact)
    bot_center_idx = top_ring_base + n_seg
    bot_ring_base = bot_center_idx + 1
    bot_ring = rings_xyz[-1].astype(float)
    bot_center = bot_ring.mean(axis=0, keepdims=True)
    verts_list.append(bot_center)
    verts_list.append(bot_ring)
    for i in range(n_seg):
        j = (i + 1) % n_seg
        faces_list.append([bot_center_idx, bot_ring_base + i, bot_ring_base + j])

    verts = np.vstack(verts_list)
    faces = np.asarray(faces_list, dtype=np.uint32)
    return verts, faces


def build_follower_latin_heel(
    xh: float,
    zh: float,
    foot_len: float,
    sole_bot_y: float,
    heel_height: float,
    n_seg: int = 24,
) -> tuple[np.ndarray, np.ndarray]:
    """Build a sculpted flared Latin dance heel + sleek arch shank for the Follower."""
    y_top = sole_bot_y + 0.002  # embed 2 mm cleanly into the outsole
    y_bot = sole_bot_y - heel_height
    cz_base = zh + 0.11 * foot_len

    # (t from 0=top to 1=bottom, ax, az, dz_shift, superellipse_p)
    profile = [
        (0.00, 0.0175, 0.0215, 0.0030, 2.3),  # heel cup seat under outsole
        (0.16, 0.0135, 0.0165, 0.0020, 2.2),  # upper taper
        (0.42, 0.0096, 0.0114, 0.0030, 2.1),  # sculpted waist
        (0.68, 0.0086, 0.0100, 0.0040, 2.0),  # narrowest waist
        (0.88, 0.0098, 0.0112, 0.0045, 2.1),  # classic Latin flare
        (1.00, 0.0108, 0.0122, 0.0045, 2.2),  # flat ground-contact heel tip
    ]
    rings = []
    for t, ax, az, dz, p in profile:
        y = y_top + t * (y_bot - y_top)
        ring2d = superellipse_ring(xh, cz_base + dz, ax, az, n=n_seg, p=p)
        ring3d = np.column_stack([ring2d[:, 0], np.full(n_seg, y), ring2d[:, 1]])
        rings.append(ring3d)
    heel_v, heel_f = loft_closed_rings(rings)

    # Sleek tapered arch shank bridging the upper heel cup forward into the midfoot sole
    shank_z0 = cz_base + 0.010
    shank_z1 = zh + 0.40 * foot_len
    shank_y_front = sole_bot_y + 0.001
    shank_y_back = sole_bot_y - min(0.32 * heel_height, 0.011)
    n_sh = 12
    shank_rings = []
    for t, z_pos, w_half, h_bot in [
        (0.0, shank_z0, 0.0135, shank_y_back),
        (0.45, shank_z0 + 0.45 * (shank_z1 - shank_z0), 0.0110, 0.55 * shank_y_back + 0.45 * sole_bot_y),
        (1.0, shank_z1, 0.0090, sole_bot_y - 0.001),
    ]:
        # Cross-section in (x, y) around the arch at z = z_pos
        ang = np.linspace(0.0, 2.0 * math.pi, n_sh, endpoint=False)
        ymid = 0.5 * (shank_y_front + h_bot)
        yhalf = max(0.5 * (shank_y_front - h_bot), 0.0015)
        rx = xh + w_half * np.cos(ang)
        ry = ymid + yhalf * np.sin(ang)
        rz = np.full(n_sh, z_pos)
        shank_rings.append(np.column_stack([rx, ry, rz]))

    sh_v_list = [r for r in shank_rings]
    sh_f_list: list[list[int]] = []
    for r in range(len(shank_rings) - 1):
        b0, b1 = r * n_sh, (r + 1) * n_sh
        for i in range(n_sh):
            j = (i + 1) % n_sh
            # Cross-section CCW in (x, y), progressing along +z -> outward normal via (b0+i, b0+j, b1+j)
            sh_f_list.append([b0 + i, b1 + j, b0 + j])
            sh_f_list.append([b0 + i, b1 + i, b1 + j])
    # Cap front (+z) and back (-z)
    c0_idx = len(shank_rings) * n_sh
    sh_v_list.append(shank_rings[0].mean(axis=0, keepdims=True))
    for i in range(n_sh):
        j = (i + 1) % n_sh
        sh_f_list.append([c0_idx, j, i])
    c1_idx = c0_idx + 1
    sh_v_list.append(shank_rings[-1].mean(axis=0, keepdims=True))
    b_last = (len(shank_rings) - 1) * n_sh
    for i in range(n_sh):
        j = (i + 1) % n_sh
        sh_f_list.append([c1_idx, b_last + i, b_last + j])

    sh_v = np.vstack(sh_v_list)
    sh_f = np.asarray(sh_f_list, dtype=np.uint32) + len(heel_v)
    return np.vstack([heel_v, sh_v]), np.vstack([heel_f, sh_f])


def build_leader_block_heel(
    xh: float,
    zh: float,
    foot_len: float,
    sole_bot_y: float,
    heel_height: float,
    n_seg: int = 24,
) -> tuple[np.ndarray, np.ndarray]:
    """Build a classic men's Latin dance shoe block heel for the Leader."""
    y_top = sole_bot_y + 0.002  # embed 2 mm cleanly into the outsole
    y_bot = sole_bot_y - heel_height
    cz_base = zh + 0.135 * foot_len
    ax_top = 0.0235
    az_top = 0.0275

    profile = [
        (0.00, 1.00, 0.000),
        (0.35, 0.98, 0.000),
        (0.85, 0.94, 0.000),
        (1.00, 0.93, 0.000),
    ]
    rings = []
    for t, sc, dz in profile:
        y = y_top + t * (y_bot - y_top)
        ring2d = superellipse_ring(xh, cz_base + dz, ax_top * sc, az_top * sc, n=n_seg, p=3.0)
        ring3d = np.column_stack([ring2d[:, 0], np.full(n_seg, y), ring2d[:, 1]])
        rings.append(ring3d)
    return loft_closed_rings(rings)


def _node_by_name(gltf: dict[str, Any], name: str) -> int:
    for i, n in enumerate(gltf["nodes"]):
        if n.get("name") == name:
            return i
    raise KeyError(f"Node not found: {name}")


def _connected_components(n_verts: int, faces: np.ndarray) -> list[np.ndarray]:
    adj: list[list[int]] = [[] for _ in range(n_verts)]
    for a, b, c in faces:
        ia, ib, ic = int(a), int(b), int(c)
        adj[ia].extend((ib, ic))
        adj[ib].extend((ia, ic))
        adj[ic].extend((ia, ib))
    vis = np.zeros(n_verts, dtype=bool)
    comps = []
    for i in range(n_verts):
        if vis[i]:
            continue
        stack = [i]
        vis[i] = True
        comp = []
        while stack:
            u = stack.pop()
            comp.append(u)
            for w in adj[u]:
                if not vis[w]:
                    vis[w] = True
                    stack.append(w)
        comps.append(np.asarray(comp, dtype=np.int64))
    return comps


def _extract_skeleton_and_anim(
    gltf: dict[str, Any], bin_buf: bytearray | bytes, role: str
) -> dict[str, Any]:
    body_ni = _node_by_name(gltf, role + "Body")
    shoe_ni = _node_by_name(gltf, role + "Shoes")
    skin = gltf["skins"][gltf["nodes"][body_ni]["skin"]]
    joints = skin["joints"]
    nj = len(joints)
    jnames = [gltf["nodes"][j]["name"] for j in joints]
    jidx = {n: i for i, n in enumerate(jnames)}
    jmap = {j: i for i, j in enumerate(joints)}
    parent = [-1] * nj
    for i, j in enumerate(joints):
        for ch in gltf["nodes"][j].get("children", []):
            if ch in jmap:
                parent[jmap[ch]] = i
    ibm = read_accessor(gltf, bin_buf, skin["inverseBindMatrices"]).reshape(nj, 4, 4).transpose(0, 2, 1)
    Jr = -ibm[:, :3, 3].astype(float)

    anim = next(a for a in gltf["animations"] if a["name"] == role + "Capture")
    times = read_accessor(gltf, bin_buf, anim["samplers"][0]["input"]).astype(float)
    N = len(times)
    fps = (N - 1) / max(float(times[-1] - times[0]), 1e-6) if N > 1 else 30.0

    root_t = np.zeros((N, 3), dtype=float)
    root_t_sampler_idx = None
    local_q = np.zeros((N, nj, 4), dtype=float)
    local_q[:, :, 3] = 1.0
    for ch in anim["channels"]:
        tgt = ch["target"]["node"]
        if tgt not in jmap:
            continue
        ji = jmap[tgt]
        out = read_accessor(gltf, bin_buf, anim["samplers"][ch["sampler"]]["output"])
        if ch["target"]["path"] == "translation" and ji == 0:
            root_t = out.astype(float)
            root_t_sampler_idx = ch["sampler"]
        elif ch["target"]["path"] == "rotation":
            local_q[:, ji] = out.astype(float)

    local_R = quat_to_rotmat(local_q)
    GR = np.zeros((N, nj, 3, 3), dtype=float)
    GP = np.zeros((N, nj, 3), dtype=float)
    for j in range(nj):
        if j == 0:
            GR[:, 0] = local_R[:, 0]
            GP[:, 0] = root_t
        else:
            pj = parent[j]
            GR[:, j] = GR[:, pj] @ local_R[:, j]
            GP[:, j] = GP[:, pj] + np.einsum("fij,j->fi", GR[:, pj], Jr[j] - Jr[pj])

    return {
        "body_ni": body_ni,
        "shoe_ni": shoe_ni,
        "joints": joints,
        "nj": nj,
        "jnames": jnames,
        "jidx": jidx,
        "parent": parent,
        "Jr": Jr,
        "N": N,
        "fps": fps,
        "anim": anim,
        "root_t": root_t,
        "root_t_sampler_idx": root_t_sampler_idx,
        "GR": GR,
        "GP": GP,
    }


def _skin_points_all_frames(
    pts: np.ndarray,
    ji: np.ndarray,
    wi: np.ndarray,
    Jr: np.ndarray,
    GR: np.ndarray,
    GP: np.ndarray,
) -> np.ndarray:
    N = GR.shape[0]
    out = np.zeros((N, len(pts), 3), dtype=float)
    for k in range(4):
        jk = ji[:, k]
        out += wi[None, :, k : k + 1] * (np.einsum("fvij,vj->fvi", GR[:, jk], pts - Jr[jk]) + GP[:, jk])
    return out


def measure_dancer_feet(
    gltf: dict[str, Any], bin_buf: bytearray | bytes, role: str
) -> dict[str, Any]:
    """Measure foot bounds and stance-frame heel-vs-forefoot elevation for one dancer."""
    sk = _extract_skeleton_and_anim(gltf, bin_buf, role)
    jidx, Jr, GR, GP, fps = sk["jidx"], sk["Jr"], sk["GR"], sk["GP"], sk["fps"]

    bprim = gltf["meshes"][gltf["nodes"][sk["body_ni"]]["mesh"]]["primitives"][0]
    Vb = read_accessor(gltf, bin_buf, bprim["attributes"]["POSITION"]).astype(float)
    JIb = read_accessor(gltf, bin_buf, bprim["attributes"]["JOINTS_0"]).astype(int)
    WIb = read_accessor(gltf, bin_buf, bprim["attributes"]["WEIGHTS_0"]).astype(float)

    sprim = gltf["meshes"][gltf["nodes"][sk["shoe_ni"]]["mesh"]]["primitives"][0]
    Vs = read_accessor(gltf, bin_buf, sprim["attributes"]["POSITION"]).astype(float)
    JIs = read_accessor(gltf, bin_buf, sprim["attributes"]["JOINTS_0"]).astype(int)
    WIs = read_accessor(gltf, bin_buf, sprim["attributes"]["WEIGHTS_0"]).astype(float)

    sides_info: dict[str, Any] = {}
    all_elev: list[np.ndarray] = []
    all_local_drop: list[np.ndarray] = []
    for side in ("Left", "Right"):
        fi = jidx[side + "Foot"]
        ti = jidx[side + "ToeBase"]
        wb = np.sum(WIb * ((JIb == fi) | (JIb == ti)), axis=1)
        fb = Vb[wb > 0.5]
        zh, zt = float(fb[:, 2].min()), float(fb[:, 2].max())
        foot_len = zt - zh
        xh = float(fb[fb[:, 2] < zh + 0.15 * foot_len, 0].mean())

        ws = np.sum(WIs * ((JIs == fi) | (JIs == ti)), axis=1)
        m_sf = (ws > 0.5) & (Vs[:, 2] > zh + 0.55 * foot_len)
        sole_bot_y = float(Vs[m_sf, 1].min())
        m_sf_bot = m_sf & (Vs[:, 1] < sole_bot_y + 0.008)

        pf = _skin_points_all_frames(Vs[m_sf_bot], JIs[m_sf_bot], WIs[m_sf_bot], Jr, GR, GP)
        fore_y = pf[:, :, 1].min(axis=1)
        fore_xz = pf[:, :, [0, 2]].mean(axis=1)
        vel = np.linalg.norm(np.diff(fore_xz, axis=0, prepend=fore_xz[:1]) * fps, axis=1)
        stance = (fore_y < np.percentile(fore_y, 40)) & (vel < 0.25)

        anchor = np.array([xh, sole_bot_y, zh + 0.11 * foot_len], dtype=float)
        pa = np.einsum("fij,j->fi", GR[:, fi], anchor - Jr[fi]) + GP[:, fi]
        elev = pa[stance, 1] - fore_y[stance]
        cos_tilt = np.maximum(GR[stance, fi, 1, 1], 0.3)
        local_drop = elev / cos_tilt
        all_elev.append(elev)
        all_local_drop.append(local_drop)

        sides_info[side] = {
            "foot_joint": fi,
            "toe_joint": ti,
            "xh": xh,
            "zh": zh,
            "zt": zt,
            "foot_len": foot_len,
            "sole_bot_y": sole_bot_y,
            "stance_mask": stance,
            "fore_y": fore_y,
            "measured_elev_m": float(np.median(elev)),
            "measured_local_drop_m": float(np.median(local_drop)),
        }

    comb_elev = np.concatenate(all_elev)
    comb_drop = np.concatenate(all_local_drop)
    lo, hi = HEEL_BOUNDS[role]
    measured_m = float(np.median(comb_drop))
    clamped_m = float(np.clip(measured_m, lo, hi))
    return {
        "role": role,
        "sk": sk,
        "sides": sides_info,
        "measured_elevation_m": float(np.median(comb_elev)),
        "measured_local_drop_m": measured_m,
        "recommended_heel_m": clamped_m,
    }


def apply_dance_heels(
    src_glb: str,
    out_glb: str,
    follower_heel_m: float | None = None,
    leader_heel_m: float | None = None,
) -> dict[str, Any]:
    """Upgrade LeaderShoes and FollowerShoes with measured heels and floor calibration."""
    gltf, bin_buf = load_glb(src_glb)
    overrides = {"Follower": follower_heel_m, "Leader": leader_heel_m}
    report: dict[str, Any] = {"src": src_glb, "out": out_glb, "dancers": {}}

    for role in ("Leader", "Follower"):
        info = measure_dancer_feet(gltf, bin_buf, role)
        sk = info["sk"]
        heel_m = info["recommended_heel_m"] if overrides[role] is None else float(overrides[role])

        shoe_ni = sk["shoe_ni"]
        prim = gltf["meshes"][gltf["nodes"][shoe_ni]["mesh"]]["primitives"][0]
        V = read_accessor(gltf, bin_buf, prim["attributes"]["POSITION"]).astype(float)
        N_old = read_accessor(gltf, bin_buf, prim["attributes"]["NORMAL"]).astype(float)
        JI = read_accessor(gltf, bin_buf, prim["attributes"]["JOINTS_0"]).astype(np.uint16)
        WI = read_accessor(gltf, bin_buf, prim["attributes"]["WEIGHTS_0"]).astype(np.float32)
        F = read_accessor(gltf, bin_buf, prim["indices"]).reshape(-1, 3).astype(np.uint32)

        # Remove old heel components (connected components strictly below outsole under the rear foot)
        comps = _connected_components(len(V), F)
        drop_mask = np.zeros(len(V), dtype=bool)
        for comp in comps:
            pts = V[comp]
            side = "Left" if float(pts[:, 0].mean()) > 0 else "Right"
            si = info["sides"][side]
            is_old_heel = (
                float(pts[:, 1].max()) <= si["sole_bot_y"] + 0.0025
                and float(pts[:, 2].max()) < si["zh"] + 0.48 * si["foot_len"]
            )
            if is_old_heel:
                drop_mask[comp] = True

        keep_v = np.nonzero(~drop_mask)[0]
        old_to_new = np.full(len(V), -1, dtype=np.int64)
        old_to_new[keep_v] = np.arange(len(keep_v))
        keep_f_mask = (~drop_mask[F]).all(axis=1)
        V_kept = V[keep_v]
        N_kept = N_old[keep_v]
        JI_kept = JI[keep_v]
        WI_kept = WI[keep_v]
        F_kept = old_to_new[F[keep_f_mask]].astype(np.uint32)

        # Build new heels for Left and Right, rigidly skinned to LeftFoot / RightFoot
        new_V_list = [V_kept]
        new_N_list = [N_kept]
        new_JI_list = [JI_kept]
        new_WI_list = [WI_kept]
        new_F_list = [F_kept]
        v_offset = len(V_kept)

        heel_vert_slices: dict[str, slice] = {}
        for side in ("Left", "Right"):
            si = info["sides"][side]
            if role == "Follower":
                hv, hf = build_follower_latin_heel(
                    si["xh"], si["zh"], si["foot_len"], si["sole_bot_y"], heel_m
                )
            else:
                hv, hf = build_leader_block_heel(
                    si["xh"], si["zh"], si["foot_len"], si["sole_bot_y"], heel_m
                )
            hn = compute_normals(hv, hf)
            h_ji = np.zeros((len(hv), 4), dtype=np.uint16)
            h_ji[:, 0] = np.uint16(si["foot_joint"])
            h_wi = np.zeros((len(hv), 4), dtype=np.float32)
            h_wi[:, 0] = 1.0

            heel_vert_slices[side] = slice(v_offset, v_offset + len(hv))
            new_V_list.append(hv)
            new_N_list.append(hn)
            new_JI_list.append(h_ji)
            new_WI_list.append(h_wi)
            new_F_list.append(hf + np.uint32(v_offset))
            v_offset += len(hv)

        V_out = np.vstack(new_V_list)
        N_out = np.vstack(new_N_list)
        JI_out = np.vstack(new_JI_list)
        WI_out = np.vstack(new_WI_list)
        F_out = np.vstack(new_F_list)

        # Calibrate floor offset on stance forefoot Y so forefoot outsole rests cleanly at y = 0
        # and the measured heel tip rests cleanly near y = 0 too.
        fore_stance_list = []
        heel_stance_list = []
        GR, GP, Jr = sk["GR"], sk["GP"], sk["Jr"]
        for side in ("Left", "Right"):
            si = info["sides"][side]
            st = si["stance_mask"]
            fore_stance_list.append(si["fore_y"][st])
            sl = heel_vert_slices[side]
            # Evaluate lowest vertices of the new heel (ground-contact heel tip)
            hv_side = V_out[sl]
            tip_mask = hv_side[:, 1] <= hv_side[:, 1].min() + 0.002
            tip_pts = hv_side[tip_mask]
            fi = si["foot_joint"]
            pt = np.einsum("fij,vj->fvi", GR[st, fi], tip_pts - Jr[fi]) + GP[st, fi][:, None, :]
            heel_stance_list.append(pt[:, :, 1].min(axis=1))

        fore_st_all = np.concatenate(fore_stance_list)
        heel_st_all = np.concatenate(heel_stance_list)
        floor_shift = float(np.percentile(fore_st_all, 10))

        # Apply floor_shift to Hips animation translation Y and node rest translation Y
        root_t_new = sk["root_t"].copy()
        root_t_new[:, 1] -= floor_shift
        root_node_idx = sk["joints"][0]
        gltf["nodes"][root_node_idx]["translation"] = [float(x) for x in root_t_new[0]]
        if sk["root_t_sampler_idx"] is not None:
            tr_acc = append_accessor(gltf, bin_buf, root_t_new.astype(np.float32), 5126, "VEC3")
            sk["anim"]["samplers"][sk["root_t_sampler_idx"]]["output"] = tr_acc

        # Write updated shoe mesh primitive accessors
        prim["attributes"]["POSITION"] = append_accessor(
            gltf, bin_buf, V_out.astype(np.float32), 5126, "VEC3", 34962, minmax=True
        )
        prim["attributes"]["NORMAL"] = append_accessor(
            gltf, bin_buf, N_out.astype(np.float32), 5126, "VEC3", 34962
        )
        prim["attributes"]["JOINTS_0"] = append_accessor(
            gltf, bin_buf, JI_out.astype(np.uint16), 5123, "VEC4", 34962
        )
        prim["attributes"]["WEIGHTS_0"] = append_accessor(
            gltf, bin_buf, WI_out.astype(np.float32), 5126, "VEC4", 34962
        )
        prim["indices"] = append_accessor(
            gltf, bin_buf, F_out.reshape(-1).astype(np.uint32), 5125, "SCALAR", 34963
        )

        fore_after = fore_st_all - floor_shift
        heel_after = heel_st_all - floor_shift
        report["dancers"][role] = {
            "measuredElevationCm": round(info["measured_elevation_m"] * 100.0, 2),
            "measuredLocalDropCm": round(info["measured_local_drop_m"] * 100.0, 2),
            "appliedHeelHeightCm": round(heel_m * 100.0, 2),
            "floorShiftCm": round(floor_shift * 100.0, 2),
            "droppedOldHeelVerts": int(drop_mask.sum()),
            "shoeVerts": int(len(V_out)),
            "shoeTris": int(len(F_out)),
            "stanceForefootYCm": {
                "p10": round(float(np.percentile(fore_after, 10)) * 100.0, 2),
                "median": round(float(np.median(fore_after)) * 100.0, 2),
                "p90": round(float(np.percentile(fore_after, 90)) * 100.0, 2),
            },
            "stanceHeelTipYCm": {
                "p10": round(float(np.percentile(heel_after, 10)) * 100.0, 2),
                "median": round(float(np.median(heel_after)) * 100.0, 2),
                "p90": round(float(np.percentile(heel_after, 90)) * 100.0, 2),
            },
        }

    write_glb(gltf, bin_buf, out_glb)
    report["outputBytes"] = os.path.getsize(out_glb)
    return report


def _parse_opt(val: str | None) -> float | None:
    if val is None or val.lower() == "auto":
        return None
    return float(val)


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if not args:
        print("Usage: add_dance_heels.py SRC_GLB [OUT_GLB] [--follower-heel auto|M] [--leader-heel auto|M]", file=sys.stderr)
        return 2
    pos = [a for a in args if not a.startswith("--")]
    opts: dict[str, str] = {}
    i = 0
    while i < len(args):
        if args[i].startswith("--") and i + 1 < len(args):
            opts[args[i]] = args[i + 1]
            i += 2
        else:
            i += 1
    src = pos[0]
    out = pos[1] if len(pos) > 1 else src
    rep = apply_dance_heels(
        src,
        out,
        follower_heel_m=_parse_opt(opts.get("--follower-heel")),
        leader_heel_m=_parse_opt(opts.get("--leader-heel")),
    )
    print("HEELS_REPORT", json.dumps(rep, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

