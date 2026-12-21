"""Unit tests for tools/mocap/add_dance_heels.py."""
from __future__ import annotations

import math
import os
import sys
from pathlib import Path

import numpy as np
import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
MOCAP_DIR = REPO_ROOT / "tools" / "mocap"
if str(MOCAP_DIR) not in sys.path:
    sys.path.insert(0, str(MOCAP_DIR))

import add_dance_heels as adh  # noqa: E402

LIVE_GLB = REPO_ROOT / "web" / "public" / "mocap" / "salsa_basic_flowhmr_smplx_clothed.glb"


def test_follower_latin_heel_geometry_is_watertight_and_sized():
    sole_y = -1.305
    heel_h = 0.028
    verts, faces = adh.build_follower_latin_heel(
        xh=0.095, zh=-0.12, foot_len=0.25, sole_bot_y=sole_y, heel_height=heel_h
    )
    assert verts.ndim == 2 and verts.shape[1] == 3
    assert faces.ndim == 2 and faces.shape[1] == 3
    assert np.isfinite(verts).all()
    assert abs(float(verts[:, 1].min()) - (sole_y - heel_h)) < 1e-6
    assert float(verts[:, 1].max()) > sole_y  # embeds cleanly into outsole
    normals = adh.compute_normals(verts, faces)
    assert np.isfinite(normals).all()
    assert np.allclose(np.linalg.norm(normals, axis=1), 1.0, atol=1e-4)
    # Bottom cap vertices must have downward normals (-Y)
    bot_mask = verts[:, 1] <= verts[:, 1].min() + 1e-5
    assert (normals[bot_mask, 1] < -0.99).sum() >= 25  # flat ground-contact bottom cap


def test_leader_block_heel_geometry_is_wider_and_lower_than_follower():
    sole_y = -1.346
    leader_h = 0.010
    follower_h = 0.028
    lv, lf = adh.build_leader_block_heel(
        xh=0.10, zh=-0.11, foot_len=0.258, sole_bot_y=sole_y, heel_height=leader_h
    )
    fv, _ = adh.build_follower_latin_heel(
        xh=0.095, zh=-0.12, foot_len=0.250, sole_bot_y=-1.305, heel_height=follower_h
    )
    assert abs(float(lv[:, 1].min()) - (sole_y - leader_h)) < 1e-6
    # Block heel ground contact width (X span) is wider than Follower's slender Latin heel tip
    l_tip = lv[lv[:, 1] <= lv[:, 1].min() + 1e-4]
    f_tip = fv[fv[:, 1] <= fv[:, 1].min() + 1e-4]
    assert np.ptp(l_tip[:, 0]) > np.ptp(f_tip[:, 0]) * 1.5
    normals = adh.compute_normals(lv, lf)
    assert np.allclose(np.linalg.norm(normals, axis=1), 1.0, atol=1e-4)


@pytest.mark.skipif(not LIVE_GLB.is_file(), reason="Live FlowHMR clothed GLB not present")
def test_live_basic_step_glb_has_heels_valid_skinning_and_grounded_stance():
    gltf, bin_buf = adh.load_glb(str(LIVE_GLB))

    heel_drops = {}
    for role in ("Leader", "Follower"):
        info = adh.measure_dancer_feet(gltf, bin_buf, role)
        sk = info["sk"]
        shoe_ni = sk["shoe_ni"]
        mesh_name = gltf["meshes"][gltf["nodes"][shoe_ni]["mesh"]]["name"]
        assert mesh_name == role + "Shoes"

        prim = gltf["meshes"][gltf["nodes"][shoe_ni]["mesh"]]["primitives"][0]
        V = adh.read_accessor(gltf, bin_buf, prim["attributes"]["POSITION"]).astype(float)
        JI = adh.read_accessor(gltf, bin_buf, prim["attributes"]["JOINTS_0"]).astype(int)
        WI = adh.read_accessor(gltf, bin_buf, prim["attributes"]["WEIGHTS_0"]).astype(float)

        assert np.isfinite(V).all()
        assert np.allclose(WI.sum(axis=1), 1.0, atol=1e-3)

        GR, GP, Jr = sk["GR"], sk["GP"], sk["Jr"]
        fore_stance = []
        heel_stance = []
        role_drops = []

        for side in ("Left", "Right"):
            si = info["sides"][side]
            fi, ti = si["foot_joint"], si["toe_joint"]
            ws = np.sum(WI * ((JI == fi) | (JI == ti)), axis=1)
            side_mask = ws > 0.5
            side_v = V[side_mask]

            # Heel geometry extends below forefoot outsole
            heel_drop = si["sole_bot_y"] - float(side_v[:, 1].min())
            role_drops.append(heel_drop)

            # All heel vertices strictly below outsole must be rigidly skinned to LeftFoot/RightFoot (NOT ToeBase)
            below_sole = side_mask & (V[:, 1] < si["sole_bot_y"] - 0.002)
            assert below_sole.sum() >= 50, f"Expected heel vertices below outsole for {role} {side}"
            heel_ji = JI[below_sole]
            heel_wi = WI[below_sole]
            foot_w = np.sum(heel_wi * (heel_ji == fi), axis=1)
            toe_w = np.sum(heel_wi * (heel_ji == ti), axis=1)
            assert float(foot_w.min()) > 0.99, f"{role} {side} heel must be rigidly weighted to {side}Foot"
            assert float(toe_w.max()) < 0.01, f"{role} {side} heel must NOT be weighted to {side}ToeBase"

            # Check stance-frame ground contact of both forefoot and heel tip
            st = si["stance_mask"]
            fore_stance.append(si["fore_y"][st])
            tip_mask = below_sole & (V[:, 1] <= float(side_v[:, 1].min()) + 0.002)
            tip_pts = V[tip_mask]
            pt = np.einsum("fij,vj->fvi", GR[st, fi], tip_pts - Jr[fi]) + GP[st, fi][:, None, :]
            heel_stance.append(pt[:, :, 1].min(axis=1))

        heel_drops[role] = float(np.mean(role_drops))
        fore_all = np.concatenate(fore_stance)
        heel_all = np.concatenate(heel_stance)

        # Both forefoot and heel tip sit cleanly near y = 0 during stance (no floating, no deep sinking)
        assert -0.005 <= float(np.median(fore_all)) <= 0.008, f"{role} stance forefoot median Y out of bounds"
        assert -0.005 <= float(np.median(heel_all)) <= 0.008, f"{role} stance heel tip median Y out of bounds"
        assert float(np.percentile(heel_all, 10)) >= -0.020, f"{role} heel sinks too deeply on flattest stance frames"

    # Follower has a taller slender Latin heel than Leader's lower block heel
    assert 0.020 <= heel_drops["Follower"] <= 0.045
    assert 0.008 <= heel_drops["Leader"] <= 0.020
    assert heel_drops["Follower"] > heel_drops["Leader"] + 0.010


@pytest.mark.skipif(not LIVE_GLB.is_file(), reason="Live FlowHMR clothed GLB not present")
def test_apply_dance_heels_is_idempotent(tmp_path):
    out1 = tmp_path / "pass1.glb"
    out2 = tmp_path / "pass2.glb"
    r1 = adh.apply_dance_heels(str(LIVE_GLB), str(out1))
    r2 = adh.apply_dance_heels(str(out1), str(out2))
    for role in ("Leader", "Follower"):
        assert r1["dancers"][role]["shoeVerts"] == r2["dancers"][role]["shoeVerts"]
        assert abs(r1["dancers"][role]["appliedHeelHeightCm"] - r2["dancers"][role]["appliedHeelHeightCm"]) < 0.05
        assert abs(r2["dancers"][role]["floorShiftCm"]) < 0.05

