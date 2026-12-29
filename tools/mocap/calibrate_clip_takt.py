#!/usr/bin/env python3
"""Footstep-locked Takt calibration of the Salsa Studio clips.

For every YouTube / PromptHMR training clip (and, for verification only, the 6 Library of Dance takes) this finds the
Takt the metronome, the count voice, the floor step markers and the music share:

* tempo (sourceBpm): from the clip's own music. The onset-envelope autocorrelation is searched for the count pulse;
  salsa percussion often makes the 2/3-pulse (dotted quarter) as strong as the count pulse, so when a peak near
  1.5x the strongest peak is comparably strong, the faster one is the count. The tempo is then refined with the
  onset comb filter. Clips without usable music fall back to the dancers' leader-left-foot bar period.
* beat phase: onset comb filter at that tempo.
* Count 1 (firstCountAt): the music beat on which the leader breaks forward with the left foot (On1: left forward on
  1, left back on 3, right back on 5, right forward / replace on 7). Every leader step votes for the count-1 residue
  (mod 8 beats) of the music grid; the circular mean of the votes picks the beat. When the feet give no clear vote,
  the bass-accent downbeat of the music is used.
* loop: whole 8-count bars from firstCountAt to the end of the clip.

Writes web/public/mocap/clip_takt.json (read by the app) and a report with step-to-beat errors.
"""
from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

import numpy as np

THIS_DIR = Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import prepare_music_audio as pma  # noqa: E402
import salsaventura_beat_sync as sbs  # noqa: E402

REPO_ROOT = THIS_DIR.parent.parent
PUBLIC = REPO_ROOT / "web/public"
DEFAULT_INDEX = PUBLIC / "mocap/training_prompthmr/index.json"
DEFAULT_AUDIO_MANIFEST = PUBLIC / "mocap/video_audio/manifest.json"
DEFAULT_GLB_ROOT = Path("/Volumes/ORICO/rgb-mocap-prototype/prompthmr_convert/glb")
DEFAULT_OUT = PUBLIC / "mocap/clip_takt.json"

TAKES = {
    "take:BasicStep": ("salsa_basic_gvhmr_smplx.glb", 1.161, 0.3111),
    "take:CrossbodyLead": ("salsa_crossbody_lead_gvhmr_smplx.glb", 1.074, 0.3152),
    "take:SpotTurn": ("salsa_spot_turn_gvhmr_smplx.glb", 1.069, 0.3143),
    "take:SheGoes": ("salsa_she_goes_gvhmr_smplx.glb", 1.053, 0.2996),
    "take:BehindTheBackSpotTurn": ("salsa_behind_the_back_gvhmr_smplx.glb", 1.23, 0.2981),
    "take:InsideTurn": ("salsa_inside_turn_gvhmr_smplx.glb", 0.981, 0.315),
}

HOP = 128
TEMPO_LO, TEMPO_HI = 105.0, 212.0
RATIO_TOL = 0.04
RATIO_REL = 0.6
FOOT_CONF_MIN = 0.30
CONTACT_FPS = 100.0


# ---------------------------------------------------------------- tempo ------------------------------------------------
def autocorr_tempo_curve(oenv: np.ndarray, sr: int, hop: int = HOP, lo: float = 60.0, hi: float = 230.0):
    o = np.asarray(oenv, float) - float(np.mean(oenv))
    ac = np.correlate(o, o, "full")[len(o) - 1:]
    ac = ac / (ac[0] + 1e-12)
    lags = np.arange(len(ac)) / (sr / hop)
    grid = np.arange(lo, hi, 0.25)
    curve = np.array([np.interp(60 / b, lags, ac) + 0.5 * np.interp(120 / b, lags, ac) for b in grid])
    return grid, curve


def curve_peaks(grid: np.ndarray, curve: np.ndarray, lo: float = 60.0, hi: float = 230.0):
    pk = [i for i in range(1, len(curve) - 1) if curve[i] >= curve[i - 1] and curve[i] >= curve[i + 1] and lo <= grid[i] <= hi]
    return [(float(grid[i]), float(curve[i])) for i in pk]


def choose_count_pulse(grid, curve, lo: float = TEMPO_LO, hi: float = TEMPO_HI,
                       ratio_tol: float = RATIO_TOL, rel: float = RATIO_REL):
    """Strongest autocorrelation peak in the count range, moved up to its 1.5x partner when that is comparably strong."""
    peaks = curve_peaks(grid, curve)
    in_range = [p for p in peaks if lo <= p[0] <= hi]
    if not in_range:
        return None, "no tempo peak"
    best = max(in_range, key=lambda p: p[1])
    faster = [p for p in in_range if abs(p[0] / (best[0] * 1.5) - 1.0) < ratio_tol]
    if faster and best[1] > 0:
        h = max(faster, key=lambda p: p[1])
        if h[1] >= rel * best[1]:
            return h[0], f"1.5x of {best[0]:.2f} (2/3 pulse)"
    return best[0], "strongest autocorrelation peak"


def refine_comb(oenv, sr, bpm, span=2.5, hop=HOP):
    best = None
    for b in np.arange(bpm - span, bpm + span, 0.02):
        sc, ph = sbs.best_phase(oenv, sr, hop, float(b), step=0.002)
        if best is None or sc > best[0]:
            best = (sc, float(b), float(ph))
    return best[1], best[2]


# ---------------------------------------------------------------- feet -------------------------------------------------
def leg_tracks(glb_path):
    """Like sbs.foot_tracks, but also with the LeftLeg / RightLeg (upper leg) joints that give the dancer's facing."""
    j, buf = sbs._read_glb(str(glb_path))
    nodes = j["nodes"]
    parent = {}
    for i, n in enumerate(nodes):
        for c in n.get("children", []):
            parent[c] = i
    trans, rot, times = {}, {}, None
    for a in j.get("animations", []):
        for ch in a["channels"]:
            smp = a["samplers"][ch["sampler"]]
            times = sbs._acc(j, buf, smp["input"])[:, 0]
            v = sbs._acc(j, buf, smp["output"])
            if ch["target"]["path"] == "translation":
                trans[ch["target"]["node"]] = v
            elif ch["target"]["path"] == "rotation":
                rot[ch["target"]["node"]] = v
    N = len(times)
    cache = {}

    def world(i):
        if i in cache:
            return cache[i]
        lt = trans.get(i)
        if lt is None:
            lt = np.tile(np.array(nodes[i].get("translation", [0, 0, 0]), float), (N, 1))
        lr = rot.get(i)
        if lr is None:
            lr = np.tile(np.array(nodes[i].get("rotation", [0, 0, 0, 1]), float), (N, 1))
        if i in parent:
            pt, pr = world(parent[i])
            wt, wr = pt + sbs._qrot(pr, lt), sbs._qmul(pr, lr)
        else:
            wt, wr = lt, lr
        cache[i] = (wt, wr)
        return wt, wr

    out = {}
    wanted = ("Hips", "LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase", "LeftLeg", "RightLeg")
    for r in j["scenes"][0]["nodes"]:
        role = nodes[r].get("name")
        if role not in ("Leader", "Follower"):
            continue
        joints = {}
        stack = [r]
        while stack:
            i = stack.pop()
            nm = nodes[i].get("name")
            if nm in wanted:
                joints[nm] = world(i)[0]
            stack.extend(nodes[i].get("children", []))
        out[role] = {"times": times, "joints": joints}
    return out


def foot_contacts(glb_path) -> list[tuple[float, str, str]]:
    """Times at which a dancer's foot becomes still (contact start), per role and side."""
    tracks = leg_tracks(glb_path)
    out = []
    for role, v in tracks.items():
        times = np.asarray(v["times"], float)
        if len(times) < 3:
            continue
        tt = np.arange(times[0], times[-1], 1 / CONTACT_FPS)
        for side in ("Left", "Right"):
            key = side + "ToeBase" if side + "ToeBase" in v["joints"] else side + "Foot"
            P = v["joints"][key]
            x = np.interp(tt, times, P[:, 0])
            z = np.interp(tt, times, P[:, 2])
            speed = np.concatenate([[0.0], np.hypot(np.diff(x), np.diff(z))]) * CONTACT_FPS
            thr = max(0.08, 0.25 * float(np.percentile(speed, 90)))
            still = speed < thr
            i = 1
            while i < len(still):
                if still[i] and not still[i - 1]:
                    j = i
                    while j < len(still) and still[j]:
                        j += 1
                    if (j - i) / CONTACT_FPS >= 0.12 and i > 2:
                        out.append((float(tt[i]), role, side))
                    i = j
                else:
                    i += 1
    out.sort()
    return out


def leader_steps(glb_path, contacts):
    """Leader foot contacts with the forward displacement (m, along the leader's facing) of the preceding swing."""
    tracks = leg_tracks(glb_path)
    L = tracks.get("Leader")
    if L is None:
        return []
    times = np.asarray(L["times"], float)
    side = L["joints"]["LeftLeg"] - L["joints"]["RightLeg"]
    f = np.cross(side, [0.0, 1.0, 0.0])
    f[:, 1] = 0.0
    f = f / np.maximum(np.linalg.norm(f, axis=1, keepdims=True), 1e-9)

    def at(arr, t):
        i = int(np.clip(np.searchsorted(times, t), 0, len(times) - 1))
        return arr[i]

    out = []
    for t, role, side_name in contacts:
        if role != "Leader":
            continue
        key = side_name + "ToeBase" if side_name + "ToeBase" in L["joints"] else side_name + "Foot"
        a = at(L["joints"][key], t - 0.35)
        b = at(L["joints"][key], t)
        fwd = float((b - a) @ at(f, t))
        out.append((t, side_name, fwd))
    return out


def count_one_votes(steps, phase, spb):
    """Each leader step votes for the count-1 residue (in beats, mod 8) of the grid (phase, spb)."""
    vals, ws = [], []
    for t, side, fwd in steps:
        pos = ((t - phase) / spb) % 8
        if side == "Left" and fwd > 0.05:      # left forward on 1
            vals.append(pos); ws.append(fwd)
        elif side == "Left" and fwd < -0.05:   # left back on 3
            vals.append(pos - 2); ws.append(-fwd)
        elif side == "Right" and fwd < -0.05:  # right back on 5
            vals.append(pos - 4); ws.append(-fwd)
        elif side == "Right" and fwd > 0.05:   # right forward on 7
            vals.append(pos - 6); ws.append(fwd)
    if not vals or sum(ws) <= 0:
        return None, 0.0, 0
    vals = np.asarray(vals); ws = np.asarray(ws)
    z = np.sum(ws * np.exp(2j * np.pi * vals / 8)) / ws.sum()
    return float((np.angle(z) / (2 * np.pi) * 8) % 8), float(abs(z)), len(vals)


def foot_tempo_fallback(steps_all, duration):
    """Leader left-foot bar period -> count tempo, when the clip has no usable music."""
    ll = [t for t, role, side in steps_all if role == "Leader" and side == "Left"]
    if len(ll) < 4:
        return None
    n = int(duration * CONTACT_FPS) + 1
    x = np.zeros(n)
    for t in ll:
        i = int(round(t * CONTACT_FPS))
        if 0 <= i < n:
            x[max(0, i - 2): i + 3] += 1.0
    x -= x.mean()
    ac = np.correlate(x, x, "full")[n - 1:]
    lags = np.arange(len(ac)) / CONTACT_FPS
    best = None
    for lag in np.arange(1.6, 4.8, 0.01):
        v = float(np.interp(lag, lags, ac))
        if best is None or v > best[0]:
            best = (v, lag)
    return 60.0 * 8 / best[1]


# ---------------------------------------------------------------- calibration ------------------------------------------
def calibrate(clip_id, audio_path, glb_path, duration_hint=None):
    y, sr = pma.decode_audio_mono(audio_path)
    dur = float(len(y) / sr)
    rms = float(np.sqrt(np.mean(y ** 2))) if len(y) else 0.0
    contacts = foot_contacts(glb_path) if glb_path and Path(glb_path).exists() else []
    steps = leader_steps(glb_path, contacts) if contacts else []
    source = "music"
    bpm0 = None
    reason = ""
    if dur >= 1.5 and rms > 1e-3:
        oenv = sbs.onset_envelope(y, sr=sr)
        grid, curve = autocorr_tempo_curve(oenv, sr)
        bpm0, reason = choose_count_pulse(grid, curve)
    if bpm0 is None:
        fb = foot_tempo_fallback(contacts, duration_hint or dur)
        if fb is None:
            return None
        bpm0, source, reason = fb, "feet", "no usable music: leader left-foot bar period"
        oenv = None
    if oenv is not None:
        bpm, phase = refine_comb(oenv, sr, bpm0)
        accent = sbs.low_band_onset(y, sr=sr)
        beats = sbs.beat_grid(bpm, phase, dur)
        db = sbs.downbeat_phase(beats, accent, sr=sr)
        bass_res, bass_conf = int(db["residue"]), float(db["confidence"])
    else:
        bpm, phase, bass_res, bass_conf = float(bpm0), 0.0, 0, 0.0
    spb = 60.0 / bpm
    foot_res, foot_conf, votes = count_one_votes(steps, phase, spb)
    if foot_res is not None and foot_conf >= FOOT_CONF_MIN:
        residue = int(round(foot_res)) % 8
        phase_source = "feet"
    else:
        residue = bass_res
        phase_source = "bass"
    first = phase + residue * spb
    while first - 8 * spb >= -1e-6:
        first -= 8 * spb
    while first < -1e-6:
        first += 8 * spb
    clip_dur = float(duration_hint) if duration_hint else dur
    bars = int(np.floor((clip_dur - first + 1e-6) / (8 * spb)))
    while bars < 1 and first - 8 * spb >= 0:
        first -= 8 * spb
        bars = int(np.floor((clip_dur - first + 1e-6) / (8 * spb)))
    errs = []
    for t, _, _ in contacts:
        k = round((t - first) / spb)
        errs.append(abs(t - (first + k * spb)))
    return {
        "sourceBpm": round(float(bpm), 2),
        "secondsPerCount": round(float(spb), 5),
        "firstCountAt": round(float(max(0.0, first)), 4),
        "bars": max(0, bars),
        "tempoSource": source,
        "tempoReason": reason,
        "phaseSource": phase_source,
        "footConfidence": round(float(foot_conf), 3),
        "footVotes": votes,
        "bassResidue": bass_res,
        "bassConfidence": round(bass_conf, 3),
        "beatPhase": round(float(phase), 4),
        "audioRms": round(rms, 4),
        "stepBeatMedianMs": round(1000 * float(np.median(errs)), 1) if errs else None,
        "stepBeatWithin80ms": round(float(np.mean(np.array(errs) <= 0.08)), 3) if errs else None,
        "contacts": len(contacts),
    }


def glb_for(entry, root: Path):
    parts = str(entry["asset"]).split("/")
    return root / parts[-2] / parts[-1]


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--index", type=Path, default=DEFAULT_INDEX)
    ap.add_argument("--audio-manifest", type=Path, default=DEFAULT_AUDIO_MANIFEST)
    ap.add_argument("--glb-root", type=Path, default=DEFAULT_GLB_ROOT)
    ap.add_argument("--out", type=Path, default=DEFAULT_OUT)
    ap.add_argument("--report", type=Path, default=None)
    args = ap.parse_args(argv)
    index = json.loads(args.index.read_text())["clips"]
    manifest = json.loads(args.audio_manifest.read_text())["clips"]
    clips = {}
    for cid, entry in index.items():
        audio = PUBLIC / manifest[cid]["audio"]
        r = calibrate(cid, audio, glb_for(entry, args.glb_root), float(entry["durationSeconds"]))
        if r is not None:
            clips[cid] = r
    takes = {}
    for tid, (glb, fc, spc) in TAKES.items():
        if tid not in manifest:
            continue
        r = calibrate(tid, PUBLIC / manifest[tid]["audio"], PUBLIC / "mocap" / glb)
        if r is None:
            continue
        r["knownFirstCountAt"] = fc
        r["knownSourceBpm"] = round(60.0 / spc, 2)
        d = (r["firstCountAt"] - fc + 4 * spc) % (8 * spc) - 4 * spc
        r["knownOffsetMs"] = round(1000 * d, 1)
        takes[tid] = r
    out = {
        "version": 1,
        "generator": "tools/mocap/calibrate_clip_takt.py",
        "clipCount": len(clips),
        "clips": dict(sorted(clips.items())),
        "takesVerification": takes,
    }
    args.out.write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8")
    if args.report:
        args.report.write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8")
    print(f"wrote {args.out} with {len(clips)} clips and {len(takes)} takes")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

