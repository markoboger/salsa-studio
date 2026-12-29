"""Beat tracking and step-to-beat sync report for Salsaventura PromptHMR clips.

Prototype for music synchronisation. It does not change GLBs, the catalog, or the web app.

Timeline: GLB frame 0 is t = 0 of the extracted audio. The audio is cut from the full YouTube
file at the catalog startSec (which already includes the 8.5 s montage offset of the Intermediate
clips) for the GLB duration.

Usage (librosa + numpy + soundfile, ffmpeg on PATH):
  python tools/mocap/salsaventura_beat_sync.py --samples 01,08,17,26,30,42 --out-dir OUT
"""
from __future__ import annotations

import argparse
import json
import os
import struct
import subprocess
from pathlib import Path

import numpy as np

SR = 22050
HOP = 128
DEFAULT_CLIPS = Path("/Volumes/ORICO/rgb-mocap-prototype/clips/salsaventura")
DEFAULT_FULL = Path("/Volumes/ORICO/rgb-mocap-prototype/clips/salsaventura_full")
DEFAULT_GLB = Path("/Volumes/ORICO/rgb-mocap-prototype/prompthmr_convert/glb/salsaventura")
DEFAULT_INDEX = Path(__file__).resolve().parents[2] / "web/public/mocap/training_prompthmr/index.json"

# Salsa count pulse. Librosa often prefers the half-time pulse (~72 BPM) of the same music.
COUNT_BPM_RANGE = (120.0, 200.0)
SEARCH_BPM_RANGE = (60.0, 220.0)


# ------------------------------------------------------------------ timing -----------------------------------------
def audio_window(catalog_entry, manifest_clip=None, montage_offset=0.0):
    """Full-video seconds [start, start + duration] that line up with GLB t = 0.

    The catalog startSec is authoritative (it already contains the montage offset). If it is
    missing, fall back to demo_start_sec + montage_offset.
    """
    duration = float(catalog_entry["durationSeconds"])
    if catalog_entry.get("startSec") is not None:
        start = float(catalog_entry["startSec"])
        source = "catalog.startSec"
    elif manifest_clip is not None:
        start = float(manifest_clip["demo_start_sec"]) + float(montage_offset or 0.0)
        source = "demo_start_sec+montage_offset"
    else:
        raise ValueError("no startSec and no manifest clip")
    return {"startSec": round(start, 4), "durationSec": round(duration, 4), "source": source}


def trimmed_offset(catalog_start, demo_start):
    """Seconds into the trimmed demo clip where GLB t = 0 lies."""
    return round(float(catalog_start) - float(demo_start), 4)


def extract_audio(video, start, duration, out_wav, sr=SR):
    os.makedirs(os.path.dirname(os.path.abspath(out_wav)), exist_ok=True)
    subprocess.run(
        ["ffmpeg", "-v", "error", "-y", "-ss", f"{start:.4f}", "-i", str(video),
         "-t", f"{duration:.4f}", "-ac", "1", "-ar", str(sr), str(out_wav)],
        check=True,
    )
    return out_wav


# ------------------------------------------------------------------ beats ------------------------------------------
def onset_envelope(y, sr=SR, hop=HOP):
    import librosa
    return librosa.onset.onset_strength(y=y, sr=sr, hop_length=hop)


def comb_score(oenv, sr, hop, bpm, phase):
    fr = sr / hop
    spb = 60.0 / bpm
    n = len(oenv)
    idx = np.round((phase + np.arange(0, (n / fr), spb)) * fr).astype(int)
    idx = idx[(idx >= 0) & (idx < n)]
    if len(idx) == 0:
        return 0.0
    return float(oenv[idx].mean())


def best_phase(oenv, sr, hop, bpm, step=0.004):
    spb = 60.0 / bpm
    best = (-1.0, 0.0)
    for ph in np.arange(0.0, spb, step):
        sc = comb_score(oenv, sr, hop, bpm, float(ph))
        if sc > best[0]:
            best = (sc, float(ph))
    return best


def tempo_candidates(oenv, sr=SR, hop=HOP, lo=SEARCH_BPM_RANGE[0], hi=SEARCH_BPM_RANGE[1], step=0.25):
    """Comb-filter score of every tempo, with its best phase. Returns list of (bpm, score, phase)."""
    mean = float(np.mean(oenv)) + 1e-9
    out = []
    for bpm in np.arange(lo, hi, step):
        sc, ph = best_phase(oenv, sr, hop, float(bpm), step=0.008)
        out.append((float(bpm), sc / mean, ph))
    return out


def local_peaks(cands, min_sep=3.0):
    peaks = []
    for i in range(1, len(cands) - 1):
        if cands[i][1] >= cands[i - 1][1] and cands[i][1] >= cands[i + 1][1]:
            peaks.append(cands[i])
    peaks.sort(key=lambda c: -c[1])
    kept = []
    for p in peaks:
        if all(abs(p[0] - k[0]) >= min_sep for k in kept):
            kept.append(p)
    return kept


def choose_count_tempo(cands, count_range=COUNT_BPM_RANGE, half_ratio=0.85):
    """Pick the salsa count pulse, resolving the half-time / double-time ambiguity.

    The strongest peak is often the half-time pulse (~72 BPM). If twice that tempo still has a
    comb score of at least half_ratio times the strongest peak and lies in the count range,
    the doubled tempo is the count pulse.
    """
    peaks = local_peaks(cands)
    if not peaks:
        return None
    top = peaks[0]
    chosen = top
    reason = "strongest comb peak"
    half = top[0] / 2.0
    double = top[0] * 2.0
    def nearest(bpm):
        return min(peaks, key=lambda p: abs(p[0] - bpm))
    if top[0] < count_range[0]:
        d = nearest(double)
        if abs(d[0] - double) < 3.0 and d[1] >= half_ratio * top[1] and count_range[0] <= d[0] <= count_range[1]:
            chosen = d
            reason = f"half-time peak {top[0]:.1f} BPM doubled to count pulse"
    elif top[0] > count_range[1]:
        h = nearest(half)
        if abs(h[0] - half) < 3.0 and count_range[0] <= h[0] <= count_range[1]:
            chosen = h
            reason = f"double-time peak {top[0]:.1f} BPM halved to count pulse"
    # refine locally on the candidate grid
    return {"bpm": round(chosen[0], 2), "score": round(chosen[1], 3), "phase": chosen[2],
            "strongestPeakBpm": round(top[0], 2), "strongestPeakScore": round(top[1], 3),
            "reason": reason,
            "peaks": [{"bpm": round(p[0], 2), "score": round(p[1], 3)} for p in peaks[:6]]}


def refine_tempo(oenv, sr, hop, bpm, span=1.5):
    best = (-1.0, bpm, 0.0)
    for b in np.arange(bpm - span, bpm + span, 0.02):
        sc, ph = best_phase(oenv, sr, hop, float(b), step=0.002)
        if sc > best[0]:
            best = (sc, float(b), float(ph))
    return best[1], best[2], best[0]


def beat_grid(bpm, phase, duration):
    spb = 60.0 / bpm
    beats = phase + np.arange(0, int(np.ceil((duration - phase) / spb)) + 1) * spb
    beats = beats[(beats >= -1e-6) & (beats <= duration + 1e-6)]
    return beats


def low_band_onset(y, sr=SR, hop=HOP, fmax=180.0):
    import librosa
    S = np.abs(librosa.stft(y, n_fft=2048, hop_length=hop))
    freqs = librosa.fft_frequencies(sr=sr, n_fft=2048)
    low = np.log1p(10.0 * S[freqs <= fmax])
    flux = np.maximum(0.0, np.diff(low, axis=1)).sum(0)
    return np.concatenate([[0.0], flux])


def downbeat_phase(beats, accent, sr=SR, hop=HOP, beats_per_phrase=8):
    """Which beat residue (mod 8) carries the bass accent. Count 1 candidate.

    Returns residue, confidence in [0, 1] (share of accent above uniform), and per-residue scores.
    """
    fr = sr / hop
    scores = []
    for r in range(beats_per_phrase):
        sel = beats[r::beats_per_phrase]
        idx = np.round(sel * fr).astype(int)
        idx = idx[(idx >= 0) & (idx < len(accent))]
        scores.append(float(accent[idx].mean()) if len(idx) else 0.0)
    scores = np.array(scores)
    total = float(scores.sum()) + 1e-9
    order = np.argsort(scores)[::-1]
    best = int(order[0])
    # confidence: how much the best residue exceeds the mean of the others, relative to the best
    others = float(np.mean(np.delete(scores, best)))
    conf = float((scores[best] - others) / (scores[best] + 1e-9))
    return {"residue": best, "confidence": round(max(0.0, conf), 3),
            "scores": [round(float(s / total), 3) for s in scores],
            "runnerUp": int(order[1])}


# ------------------------------------------------------------------ music / speech ---------------------------------
def music_sections(y, sr=SR, win=0.5):
    """Label the clip as music, intro/outro without harmonic music, or quiet.

    Salsa harmony drops out for about a second inside a phrase while percussion continues, so a
    short harmonic dip is still music. A window is non-music only when the harmonic energy,
    smoothed over 2.5 s, stays low. Leading and trailing non-music regions are intro/outro
    (often a spoken count-in or percussion only); beat snapping abstains there.
    """
    import librosa
    hop = int(sr * 0.1)
    rms = librosa.feature.rms(y=y, frame_length=2 * hop, hop_length=hop)[0]
    yh, _yp = librosa.effects.hpss(y)
    rh = librosa.feature.rms(y=yh, frame_length=2 * hop, hop_length=hop)[0]
    # median smooth over 2.5 s
    k = 25
    pad = k // 2
    padded = np.pad(rh, (pad, pad), mode="edge")
    smooth = np.array([np.median(padded[i:i + k]) for i in range(len(rh))])
    ref = float(np.percentile(smooth, 90)) + 1e-9
    thr = 0.22 * ref
    quiet_thr = max(0.004, 0.08 * float(np.percentile(rms, 90)))
    duration = len(y) / sr
    nwin = max(1, int(np.ceil(duration / win)))
    labels = []
    for w in range(nwin):
        t0 = w * win
        t1 = min(duration, (w + 1) * win)
        a = int(t0 / 0.1)
        b = max(a + 1, int(t1 / 0.1))
        h = float(np.mean(smooth[a:b])) if a < len(smooth) else 0.0
        r = float(np.mean(rms[a:b])) if a < len(rms) else 0.0
        if h >= thr:
            label = "music"
        elif r < quiet_thr:
            label = "quiet"
        else:
            label = "non-music"
        labels.append({"start": round(t0, 2), "end": round(t1, 2), "label": label})
    # interior non-music shorter than 2 s is a harmonic dip inside the music
    music_idx = [i for i, sct in enumerate(labels) if sct["label"] == "music"]
    if music_idx:
        first, last = music_idx[0], music_idx[-1]
        for i in range(first, last + 1):
            if labels[i]["label"] != "music":
                labels[i]["label"] = "music"
        for i in range(0, first):
            if labels[i]["label"] == "non-music":
                labels[i]["label"] = "intro"
        for i in range(last + 1, len(labels)):
            if labels[i]["label"] == "non-music":
                labels[i]["label"] = "outro"
    else:
        for sct in labels:
            if sct["label"] == "non-music":
                sct["label"] = "no-music"
    return labels


def label_at(sections, t):
    for sec in sections:
        if sec["start"] <= t < sec["end"]:
            return sec["label"]
    return sections[-1]["label"] if sections else "music"


def merge_sections(sections):
    """Merge neighbouring windows. Quiet gaps inside an intro or outro stay part of that intro/outro."""
    norm = []
    for sec in sections:
        label = sec["label"]
        norm.append({"start": sec["start"], "end": sec["end"], "label": label})
    # quiet before the first music belongs to the intro; quiet after the last music belongs to the outro
    music = [i for i, sec in enumerate(norm) if sec["label"] == "music"]
    if music:
        for i in range(music[0]):
            if norm[i]["label"] == "quiet":
                norm[i]["label"] = "intro"
        for i in range(music[-1] + 1, len(norm)):
            if norm[i]["label"] == "quiet":
                norm[i]["label"] = "outro"
    merged = []
    for sec in norm:
        if merged and merged[-1]["label"] == sec["label"]:
            merged[-1]["end"] = sec["end"]
        else:
            merged.append(dict(sec))
    return merged


# ------------------------------------------------------------------ GLB feet ---------------------------------------
def _read_glb(path):
    b = Path(path).read_bytes()
    jl = struct.unpack("<I", b[12:16])[0]
    j = json.loads(b[20:20 + jl])
    off = 20 + jl
    bl = struct.unpack("<I", b[off:off + 4])[0]
    return j, b[off + 8:off + 8 + bl]


def _acc(j, buf, i):
    a = j["accessors"][i]
    bv = j["bufferViews"][a["bufferView"]]
    if "extensions" in bv:
        raise RuntimeError("compressed bufferView; use the uncompressed GLB")
    dt = {5126: np.float32, 5123: np.uint16, 5125: np.uint32, 5121: np.uint8, 5122: np.int16}[a["componentType"]]
    n = {"SCALAR": 1, "VEC3": 3, "VEC4": 4, "MAT4": 16}[a["type"]]
    start = bv.get("byteOffset", 0) + a.get("byteOffset", 0)
    item = np.dtype(dt).itemsize
    stride = bv.get("byteStride")
    if stride and stride != n * item:
        arr = np.ndarray((a["count"], n), dtype=dt, buffer=buf, offset=start, strides=(stride, item))
    else:
        arr = np.frombuffer(buf, dtype=dt, count=a["count"] * n, offset=start).reshape(a["count"], n)
    return arr.astype(np.float64)


def _qmul(a, b):
    ax, ay, az, aw = a[..., 0], a[..., 1], a[..., 2], a[..., 3]
    bx, by, bz, bw = b[..., 0], b[..., 1], b[..., 2], b[..., 3]
    return np.stack([aw * bx + ax * bw + ay * bz - az * by,
                     aw * by - ax * bz + ay * bw + az * bx,
                     aw * bz + ax * by - ay * bx + az * bw,
                     aw * bw - ax * bx - ay * by - az * bz], -1)


def _qrot(q, v):
    qv = q[..., :3]
    t = 2 * np.cross(qv, v)
    return v + q[..., 3:4] * t + np.cross(qv, t)


def foot_tracks(path):
    """World positions of Hips and toe/foot joints per dancer from an uncompressed GLB."""
    j, buf = _read_glb(path)
    nodes = j["nodes"]
    parent = {}
    for i, n in enumerate(nodes):
        for c in n.get("children", []):
            parent[c] = i
    trans, rot, times = {}, {}, None
    for a in j.get("animations", []):
        for ch in a["channels"]:
            s = a["samplers"][ch["sampler"]]
            times = _acc(j, buf, s["input"])[:, 0]
            v = _acc(j, buf, s["output"])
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
            wt, wr = pt + _qrot(pr, lt), _qmul(pr, lr)
        else:
            wt, wr = lt, lr
        cache[i] = (wt, wr)
        return wt, wr

    out = {}
    for r in j["scenes"][0]["nodes"]:
        role = nodes[r].get("name")
        if role not in ("Leader", "Follower"):
            continue
        joints = {}
        stack = [r]
        while stack:
            i = stack.pop()
            nm = nodes[i].get("name")
            if nm in ("Hips", "LeftFoot", "RightFoot", "LeftToeBase", "RightToeBase"):
                joints[nm] = world(i)[0]
            stack.extend(nodes[i].get("children", []))
        out[role] = {"times": times, "joints": joints}
    return out


def horizontal_speed(P, fps):
    v = np.linalg.norm(np.diff(P[:, [0, 2]], axis=0), axis=1) * fps
    v = np.concatenate([[v[0]], v])
    return np.convolve(v, np.ones(3) / 3, mode="same")


def foot_arrivals(P, fps, move_thr=0.18, min_gap=0.18):
    """Times at which a foot finishes a swing and arrives (speed falls after a speed peak)."""
    from scipy.signal import find_peaks
    v = horizontal_speed(P, fps)
    pk, _ = find_peaks(v, prominence=0.06, distance=max(1, int(0.20 * fps)))
    out = []
    n = len(v)
    for p in pk:
        if v[p] < move_thr:
            continue
        j = int(p)
        thr = max(0.08, 0.25 * v[p])
        while j + 1 < n and v[j + 1] < v[j] and v[j] > thr:
            j += 1
        out.append(j / fps)
    ded = []
    for t in out:
        if ded and t - ded[-1] < min_gap:
            continue
        ded.append(float(t))
    return ded


def clip_steps(glb_path):
    tracks = foot_tracks(glb_path)
    steps = []
    for role, v in tracks.items():
        times = v["times"]
        fps = 1.0 / float(np.median(np.diff(times))) if len(times) > 1 else 25.0
        for side in ("Left", "Right"):
            key = side + "ToeBase" if side + "ToeBase" in v["joints"] else side + "Foot"
            for t in foot_arrivals(v["joints"][key], fps):
                steps.append({"t": round(t, 3), "role": role, "foot": side[0]})
    steps.sort(key=lambda s: s["t"])
    # one dancer cannot land two steps within 0.16 s; keep the first
    kept = []
    last = {}
    for st in steps:
        prev = last.get(st["role"])
        if prev is not None and st["t"] - prev < 0.16:
            continue
        kept.append(st)
        last[st["role"]] = st["t"]
    return kept, tracks


# ------------------------------------------------------------------ sync metrics -----------------------------------
def nearest_errors(events, beats):
    events = np.asarray(events, float)
    beats = np.asarray(beats, float)
    if len(events) == 0 or len(beats) == 0:
        return np.array([])
    idx = np.abs(events[:, None] - beats[None, :]).argmin(1)
    return beats[idx] - events  # signed: positive = beat after event


def error_stats(signed):
    signed = np.asarray(signed, float)
    if len(signed) == 0:
        return {"n": 0}
    a = np.abs(signed)
    return {"n": int(len(a)),
            "medianMs": round(1000 * float(np.median(a)), 1),
            "meanMs": round(1000 * float(np.mean(a)), 1),
            "within50ms": round(float(np.mean(a <= 0.050)), 3),
            "within80ms": round(float(np.mean(a <= 0.080)), 3)}


def snap_to_beats(events, beats):
    events = np.asarray(events, float)
    beats = np.asarray(beats, float)
    idx = np.abs(events[:, None] - beats[None, :]).argmin(1)
    return beats[idx]


def best_constant_shift(events, beats, bpm, step=0.002):
    """Shift the beat grid by a constant so steps sit as close as possible to beats.
    Returns shift seconds (added to beats), and errors after the shift."""
    spb = 60.0 / bpm
    best = (1e9, 0.0)
    for sh in np.arange(-spb / 2, spb / 2, step):
        err = np.median(np.abs(nearest_errors(events, np.asarray(beats) + sh)))
        if err < best[0]:
            best = (float(err), float(sh))
    shifted = np.asarray(beats) + best[1]
    return best[1], nearest_errors(events, shifted)


def phase_concentration(events, bpm, phase):
    events = np.asarray(events, float)
    if len(events) == 0:
        return 0.0
    spb = 60.0 / bpm
    ang = 2 * np.pi * ((events - phase) / spb)
    return float(np.abs(np.mean(np.exp(1j * ang))))


# ------------------------------------------------------------------ report -----------------------------------------
def _first_music(sections):
    for sec in sections:
        if sec["label"] == "music":
            return sec["start"]
    return None


def analyse_clip(num, ctx, out_dir, check_montage=True):
    import soundfile as sf
    entry = ctx["catalog"][f"yt:salsaventura:{num}"]
    stem = entry["asset"].split("/")[-1].replace("_prompthmr_smplx_clothed.glb", "")
    man = ctx["manifest"][stem]
    offset = float(ctx["offsets"].get(stem, 0.0))
    win = audio_window(entry, man, offset)
    wav = os.path.join(out_dir, "audio", f"{num}.wav")
    extract_audio(ctx["full"] / f"{stem}.mp4", win["startSec"], win["durationSec"], wav)
    y, sr = sf.read(wav, dtype="float32")
    duration = len(y) / sr

    oenv = onset_envelope(y, sr)
    cands = tempo_candidates(oenv, sr)
    choice = choose_count_tempo(cands)
    bpm, phase, score = refine_tempo(oenv, sr, HOP, choice["bpm"])
    beats = beat_grid(bpm, phase, duration)
    accent = low_band_onset(y, sr)
    db = downbeat_phase(beats, accent, sr)
    sections = music_sections(y, sr)
    merged = merge_sections(sections)

    glb = ctx["glb"] / f"{stem}_prompthmr_smplx.glb"
    steps, _ = clip_steps(glb)
    for s in steps:
        s["section"] = label_at(sections, s["t"])
    music_steps = [s for s in steps if s["section"] == "music"]
    abstained = [s for s in steps if s["section"] != "music"]
    ev = [s["t"] for s in music_steps]
    pre = nearest_errors(ev, beats)
    snapped = snap_to_beats(ev, beats) if len(ev) else np.array([])
    post = nearest_errors(snapped, beats) if len(ev) else np.array([])
    shift, shifted_err = best_constant_shift(ev, beats, bpm) if len(ev) else (0.0, np.array([]))

    # downbeat times: beats whose index mod 8 == residue
    downbeats = beats[db["residue"]::8]

    result = {
        "clip": f"yt:salsaventura:{num}",
        "stem": stem,
        "playlist": man.get("playlist_title"),
        "title": man.get("title"),
        "audio": {"startSecFullVideo": win["startSec"], "durationSec": round(duration, 3),
                  "startSource": win["source"], "demoStartSec": man.get("demo_start_sec"),
                  "montageOffsetSec": offset,
                  "trimmedClipOffsetSec": trimmed_offset(win["startSec"], man.get("demo_start_sec", 0.0)),
                  "wav": wav},
        "tempo": {"countBpm": round(bpm, 2), "beatPhaseSec": round(phase, 3),
                  "secondsPerBeat": round(60.0 / bpm, 4), "combScore": round(score / (float(np.mean(oenv)) + 1e-9), 3),
                  "choice": choice["reason"], "strongestPeakBpm": choice["strongestPeakBpm"],
                  "peaks": choice["peaks"], "beats": int(len(beats))},
        "downbeat": {"countOneResidue": db["residue"], "confidence": db["confidence"],
                     "residueScores": db["scores"],
                     "firstCountOneSec": round(float(downbeats[0]), 3) if len(downbeats) else None,
                     "countOnes": [round(float(t), 3) for t in downbeats]},
        "sections": merged,
        "steps": {"detected": len(steps), "inMusic": len(music_steps), "abstained": len(abstained),
                  "phaseConcentration": round(phase_concentration(ev, bpm, phase), 3)},
        "preSnap": error_stats(pre),
        "postSnap": error_stats(post),
        "afterConstantShift": {"shiftMs": round(1000 * shift, 1), **error_stats(shifted_err)},
        "chanceMedianMs": round(1000 * (60.0 / bpm) / 4.0, 1),
        "perDancer": {},
    }
    for role in ("Leader", "Follower"):
        rev = [st["t"] for st in music_steps if st["role"] == role]
        result["perDancer"][role] = {"n": len(rev),
                                     "phaseConcentration": round(phase_concentration(rev, bpm, phase), 3),
                                     **error_stats(nearest_errors(rev, beats))}

    if check_montage and offset:
        wrong_start = float(man["demo_start_sec"])
        wrong_wav = os.path.join(out_dir, "audio", f"{num}_without_montage_offset.wav")
        extract_audio(ctx["full"] / f"{stem}.mp4", wrong_start, win["durationSec"], wrong_wav)
        yw, _ = sf.read(wrong_wav, dtype="float32")
        oenv_w = onset_envelope(yw, sr)
        cw = choose_count_tempo(tempo_candidates(oenv_w, sr))
        bpm_w, phase_w, _ = refine_tempo(oenv_w, sr, HOP, cw["bpm"])
        beats_w = beat_grid(bpm_w, phase_w, len(yw) / sr)
        pre_w = nearest_errors(ev, beats_w)
        # audio identity: the extracted window must match the full video at catalog startSec,
        # and the trimmed demo clip at catalog startSec - demo_start_sec.
        result["montageCheck"] = {
            "offsetSec": offset,
            "correctStartSec": win["startSec"],
            "withoutOffsetStartSec": wrong_start,
            "catalogMatchesDemoPlusOffset": abs(win["startSec"] - (float(man["demo_start_sec"]) + offset)) < 0.05,
            "introSecondsBeforeMusicCorrect": _first_music(sections),
            "introSecondsBeforeMusicWithoutOffset": _first_music(music_sections(yw, sr)),
            "correct": {"bpm": round(bpm, 2), "phaseConcentration": round(phase_concentration(ev, bpm, phase), 3),
                        **error_stats(pre)},
            "withoutOffset": {"bpm": round(bpm_w, 2),
                              "phaseConcentration": round(phase_concentration(ev, bpm_w, phase_w), 3),
                              **error_stats(pre_w)},
        }
    result["_steps"] = steps
    return result


def load_context(args):
    catalog = json.loads(Path(args.index).read_text())["clips"]
    manifest = {c["stem"]: c for c in json.loads((Path(args.clips) / "manifest.json").read_text())["clips"]}
    offsets = json.loads((Path(args.clips) / "montage_offsets.json").read_text())
    return {"catalog": catalog, "manifest": manifest, "offsets": offsets,
            "full": Path(args.full), "glb": Path(args.glb)}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--samples", default="01,08,17,26,30,42")
    ap.add_argument("--out-dir", default=".ks169/sync_report")
    ap.add_argument("--index", default=str(DEFAULT_INDEX))
    ap.add_argument("--clips", default=str(DEFAULT_CLIPS))
    ap.add_argument("--full", default=str(DEFAULT_FULL))
    ap.add_argument("--glb", default=str(DEFAULT_GLB))
    args = ap.parse_args(argv)
    out_dir = args.out_dir
    os.makedirs(out_dir, exist_ok=True)
    ctx = load_context(args)
    report = []
    for num in [s.strip() for s in args.samples.split(",") if s.strip()]:
        r = analyse_clip(num, ctx, out_dir)
        steps = r.pop("_steps")
        json.dump(steps, open(os.path.join(out_dir, f"steps_{num}.json"), "w"), indent=1)
        report.append(r)
        print(json.dumps({k: r[k] for k in ("clip", "playlist", "tempo", "downbeat", "preSnap", "postSnap",
                                           "afterConstantShift", "steps", "audio")} |
                         ({"montageCheck": r["montageCheck"]} if "montageCheck" in r else {}), indent=1))
    json.dump(report, open(os.path.join(out_dir, "sync_report.json"), "w"), indent=2)
    print("WROTE", os.path.join(out_dir, "sync_report.json"))


if __name__ == "__main__":
    main()
