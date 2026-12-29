#!/usr/bin/env python3
"""Prepare original clip video audio and openly licensed salsa songs for Salsa Studio.

Responsibilities:
1. Extract per-clip original video audio (.m4a, AAC 96 kbps) from ORICO source MP4s for all
   PromptHMR training clips (aligned so audio t=0 is GLB frame 0) into gitignored
   web/public/mocap/video_audio/<batch>/<stem>.m4a, and compute each clip's BPM & count-1
   beat grid into web/public/mocap/video_audio/manifest.json (including the 6 existing
   Library of Dance *_gvhmr_audio.m4a files).
2. Download, transcode (.m4a, AAC 128 kbps), and beat-analyze openly licensed (CC BY 3.0)
   salsa / Cuban / Latin dance tracks into web/public/music/ and write
   web/public/music/songs.json.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import json
import os
from pathlib import Path
import subprocess
import sys
import time
import urllib.request

import numpy as np

THIS_DIR = Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import salsaventura_beat_sync as sbs

REPO_ROOT = THIS_DIR.parent.parent
DEFAULT_ORICO_CLIPS = Path("/Volumes/ORICO/rgb-mocap-prototype/clips")
DEFAULT_PROMPTHMR_INDEX = REPO_ROOT / "web/public/mocap/training_prompthmr/index.json"
DEFAULT_VIDEO_AUDIO_DIR = REPO_ROOT / "web/public/mocap/video_audio"
DEFAULT_MUSIC_DIR = REPO_ROOT / "web/public/music"

# Existing 6 Library of Dance takes (kept in web/public/mocap/*_gvhmr_audio.m4a)
LIBRARY_OF_DANCE_TAKES: list[tuple[str, str]] = [
    ("take:BasicStep", "mocap/salsa_basic_gvhmr_audio.m4a"),
    ("take:CrossbodyLead", "mocap/salsa_crossbody_lead_gvhmr_audio.m4a"),
    ("take:SpotTurn", "mocap/salsa_spot_turn_gvhmr_audio.m4a"),
    ("take:SheGoes", "mocap/salsa_she_goes_gvhmr_audio.m4a"),
    ("take:BehindTheBackSpotTurn", "mocap/salsa_behind_the_back_gvhmr_audio.m4a"),
    ("take:InsideTurn", "mocap/salsa_inside_turn_gvhmr_audio.m4a"),
]

# Distinct openly licensed (CC BY 3.0, allows redistribution and tempo modification; no ND/NC)
# salsa, Cuban, and Latin dance tracks from Wikimedia Commons.
OPEN_SALSA_SONGS: list[dict[str, str]] = [
    {
        "id": "no-frills-salsa",
        "title": "No Frills Salsa",
        "artist": "Kevin MacLeod",
        "style": "Salsa",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:No_Frills_Salsa_(ISRC_USUAN1100133).mp3",
        "attribution": "No Frills Salsa by Kevin MacLeod (incompetech.com), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/b/b3/No_Frills_Salsa_%28ISRC_USUAN1100133%29.mp3",
    },
    {
        "id": "hot-salsa",
        "title": "Hot Salsa",
        "artist": "Jason Shaw (Audionautix)",
        "style": "Salsa",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:Audionautix-com-ccby-hotsalsa.mp3",
        "attribution": "Hot Salsa — music by audionautix.com (Jason Shaw), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/c/c2/Audionautix-com-ccby-hotsalsa.mp3",
    },
    {
        "id": "cuban-sandwich",
        "title": "Cuban Sandwich",
        "artist": "Kevin MacLeod",
        "style": "Cuban / Latin",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:Cuban_Sandwich_(ISRC_USUAN1600005).mp3",
        "attribution": "Cuban Sandwich by Kevin MacLeod (incompetech.com), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/0/0e/Cuban_Sandwich_%28ISRC_USUAN1600005%29.mp3",
    },
    {
        "id": "no-frills-comparsa",
        "title": "No Frills Comparsa",
        "artist": "Kevin MacLeod",
        "style": "Afro-Cuban Comparsa",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:No_Frills_Comparsa_(ISRC_USUAN1100285).mp3",
        "attribution": "No Frills Comparsa by Kevin MacLeod (incompetech.com), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/4/46/No_Frills_Comparsa_%28ISRC_USUAN1100285%29.mp3",
    },
    {
        "id": "no-frills-cumbia",
        "title": "No Frills Cumbia",
        "artist": "Kevin MacLeod",
        "style": "Cumbia / Latin",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:No_Frills_Cumbia_(ISRC_USUAN1100275).mp3",
        "attribution": "No Frills Cumbia by Kevin MacLeod (incompetech.com), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/3/35/No_Frills_Cumbia_%28ISRC_USUAN1100275%29.mp3",
    },
    {
        "id": "peppy-pepe",
        "title": "Peppy Pepe",
        "artist": "Kevin MacLeod",
        "style": "Latin / Salsa-style",
        "license": "CC BY 3.0",
        "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        "sourceUrl": "https://commons.wikimedia.org/wiki/File:Peppy_Pepe_(ISRC_USUAN1100115).mp3",
        "attribution": "Peppy Pepe by Kevin MacLeod (incompetech.com), CC BY 3.0",
        "downloadUrl": "https://upload.wikimedia.org/wikipedia/commons/b/b0/Peppy_Pepe_%28ISRC_USUAN1100115%29.mp3",
    },
]


def resolve_source_video(entry: dict, orico_clips: Path = DEFAULT_ORICO_CLIPS) -> tuple[Path, str]:
    """Return (source_mp4_path, batch_subdir) for one PromptHMR index entry."""
    batch = str(entry.get("batch") or "unknown")
    asset = str(entry["asset"])
    stem = Path(asset).name.replace("_prompthmr_smplx_clothed.glb", "")
    if batch == "salsaventura":
        full_p = orico_clips / "salsaventura_full" / f"{stem}.mp4"
        if full_p.exists():
            return full_p, "salsaventura"
        return orico_clips / "salsaventura" / f"{stem}.mp4", "salsaventura"
    if batch == "training_84":
        vid_dir = Path(asset).parent.name
        return orico_clips / vid_dir / f"{stem}.mp4", vid_dir
    return orico_clips / batch / f"{stem}.mp4", batch


def clip_audio_relpath(entry: dict) -> str:
    """Relative web path under web/public/ for a PromptHMR clip's extracted .m4a."""
    batch = str(entry.get("batch") or "unknown")
    asset = str(entry["asset"])
    stem = Path(asset).name.replace("_prompthmr_smplx_clothed.glb", "")
    subdir = Path(asset).parent.name if batch == "training_84" else batch
    return f"mocap/video_audio/{subdir}/{stem}.m4a"


def decode_audio_mono(audio_path: Path, sr: int = sbs.SR) -> tuple[np.ndarray, int]:
    """Decode any ffmpeg-supported audio file to mono float32 PCM at sr."""
    proc = subprocess.run(
        [
            "ffmpeg", "-v", "error", "-i", str(audio_path), "-vn",
            "-ac", "1", "-ar", str(sr), "-f", "s16le", "pipe:1",
        ],
        check=True,
        capture_output=True,
    )
    y = np.frombuffer(proc.stdout, dtype=np.int16).astype(np.float32) / 32768.0
    return y, sr


def analyze_beat_grid(y: np.ndarray, sr: int = sbs.SR) -> dict[str, float]:
    """Detect salsa count BPM, beat phase, and count-1 offset from a mono waveform."""
    dur = float(len(y) / sr) if sr > 0 else 0.0
    if dur < 1.5 or float(np.max(np.abs(y))) < 1e-4:
        return {"bpm": 145.0, "firstBeatSec": 0.0, "durationSec": round(dur, 3), "downbeatConfidence": 0.0}
    oenv = sbs.onset_envelope(y, sr=sr)
    cands = sbs.tempo_candidates(oenv, sr=sr)
    chosen = sbs.choose_count_tempo(cands)
    if chosen is None:
        return {"bpm": 145.0, "firstBeatSec": 0.0, "durationSec": round(dur, 3), "downbeatConfidence": 0.0}
    coarse = float(chosen["bpm"])
    while coarse < 105.0:
        coarse *= 2.0
    while coarse > 210.0:
        coarse /= 2.0
    bpm, phase, _ = sbs.refine_tempo(oenv, sr, sbs.HOP, coarse)
    beats = sbs.beat_grid(bpm, phase, dur)
    accent = sbs.low_band_onset(y, sr=sr)
    db = sbs.downbeat_phase(beats, accent, sr=sr)
    residue = int(db["residue"])
    first_count1 = float(beats[residue]) if residue < len(beats) else float(phase)
    return {
        "bpm": round(float(bpm), 2),
        "firstBeatSec": round(first_count1, 4),
        "durationSec": round(dur, 3),
        "downbeatConfidence": round(float(db["confidence"]), 3),
    }


def _smooth_db(y: np.ndarray, sr: int, win: float = 0.05, smooth: float = 2.0) -> tuple[np.ndarray, float]:
    """Short-window RMS in dB, smoothed over a few seconds. Returns (curve, window seconds)."""
    hop = max(1, int(win * sr))
    n = max(1, (len(y) - hop) // hop)
    rms = np.array([np.sqrt(np.mean(y[i * hop : i * hop + hop] ** 2)) for i in range(n)])
    db = 20.0 * np.log10(rms + 1e-9)
    k = max(1, int(round(smooth / win)))
    return np.convolve(db, np.ones(k) / k, mode="same"), win


def _level_between(db: np.ndarray, win: float, t0: float, t1: float) -> float:
    i0 = max(0, int(t0 / win))
    i1 = min(len(db), max(i0 + 1, int(t1 / win)))
    return float(np.mean(db[i0:i1])) if i1 > i0 else -120.0


def analyze_song_groove(y: np.ndarray, sr: int = sbs.SR) -> dict[str, float]:
    """Pick a mid-song groove for an open salsa song.

    Tempo and Count-1 phase are estimated on the middle of the track (15%-90%), so intro and outro do not
    pull the grid. grooveStartSec is a Count-1 downbeat well past the intro (search window roughly
    20-45% of the track, at least 20 s in when the track allows) whose following phrases carry the full,
    steady groove. grooveEndSec is grooveStartSec plus a whole number of 8-beat phrases, ending before the
    outro fade, so looping wraps back exactly onto grooveStartSec and never into the intro.
    """
    dur = float(len(y) / sr) if sr > 0 else 0.0
    base = analyze_beat_grid(y, sr)
    if dur < 30.0:
        return {**base, "grooveStartSec": base["firstBeatSec"], "grooveEndSec": round(dur, 3), "groovePhrases": 0}
    a0, a1 = 0.15 * dur, 0.90 * dur
    seg = y[int(a0 * sr) : int(a1 * sr)]
    oenv_seg = sbs.onset_envelope(seg, sr=sr)
    chosen = sbs.choose_count_tempo(sbs.tempo_candidates(oenv_seg, sr=sr))
    coarse = float(chosen["bpm"]) if chosen is not None else float(base["bpm"])
    while coarse < 105.0:
        coarse *= 2.0
    while coarse > 210.0:
        coarse /= 2.0
    bpm, phase_seg, _ = sbs.refine_tempo(oenv_seg, sr, sbs.HOP, coarse)
    spb = 60.0 / bpm
    phrase = 8.0 * spb
    phase = (phase_seg + a0) % spb
    beats = sbs.beat_grid(bpm, phase, dur)

    low = sbs.low_band_onset(y, sr=sr)
    fr = sr / sbs.HOP

    def low_at(t: float) -> float:
        i = int(round(t * fr))
        if i < 0 or i >= len(low):
            return 0.0
        return float(low[max(0, i - 2) : i + 3].max())

    scores = []
    for r in range(8):
        sel = [beats[i] for i in range(r, len(beats), 8) if a0 <= beats[i] <= a1]
        scores.append(float(np.mean([low_at(t) for t in sel])) if sel else 0.0)
    scores_arr = np.array(scores)
    residue = int(np.argmax(scores_arr))
    others = float(np.mean(np.delete(scores_arr, residue)))
    conf = max(0.0, (float(scores_arr[residue]) - others) / (float(scores_arr[residue]) + 1e-9))
    count1 = [float(beats[i]) for i in range(residue, len(beats), 8)]

    db, win = _smooth_db(y, sr)
    ref = float(np.median(db[int(a0 / win) : int(a1 / win)]))

    outro = dur
    i = len(db) - 1
    while i > 0 and db[i] < ref - 6.0:
        i -= 1
    outro = min(dur, (i + 1) * win + 1.0)

    lo = max(20.0, 0.20 * dur) if dur >= 60.0 else 0.20 * dur
    hi = min(60.0, 0.45 * dur)
    if hi < lo:
        hi = lo + phrase
    cands = [t for t in count1 if lo <= t <= hi]
    if not cands:
        cands = [t for t in count1 if t >= 10.0][:4] or count1[:1]

    def start_score(t: float) -> float:
        first = _level_between(db, win, t, t + 2 * phrase) - ref
        levels = [_level_between(db, win, t + k * phrase, t + (k + 1) * phrase) - ref for k in range(4)]
        steady = -float(np.std(levels))
        return first + 0.5 * steady

    start = max(cands, key=start_score)

    n = int(np.floor((outro - 0.5 - start) / phrase))
    n = max(1, n)
    end = start + n * phrase
    return {
        "bpm": round(float(bpm), 2),
        "firstBeatSec": round(float(start), 4),
        "grooveStartSec": round(float(start), 4),
        "grooveEndSec": round(float(end), 4),
        "groovePhrases": int(n),
        "durationSec": round(dur, 3),
        "downbeatConfidence": round(float(conf), 3),
    }


def extract_clip_m4a(src_mp4: Path, start_sec: float, duration_sec: float, out_m4a: Path, bitrate: str = "96k") -> None:
    """Extract [start_sec, start_sec + duration_sec] from src_mp4 to AAC .m4a."""
    out_m4a.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        "ffmpeg", "-y", "-v", "error",
        "-ss", f"{max(0.0, start_sec):.4f}",
        "-i", str(src_mp4),
        "-t", f"{max(0.1, duration_sec):.4f}",
        "-vn", "-c:a", "aac", "-b:a", bitrate, "-ar", "44100", "-ac", "2",
        "-movflags", "+faststart",
        str(out_m4a),
    ]
    subprocess.run(cmd, check=True)


def prepare_open_songs(music_dir: Path = DEFAULT_MUSIC_DIR, tmp_dir: Path = Path("/tmp/salsa_open_songs")) -> dict:
    music_dir.mkdir(parents=True, exist_ok=True)
    tmp_dir.mkdir(parents=True, exist_ok=True)
    # Remove any old alternate track if present
    alt_old = music_dir / "no-frills-salsa-alt.m4a"
    if alt_old.exists():
        alt_old.unlink()

    songs_out = []
    for t in OPEN_SALSA_SONGS:
        slug = t["id"]
        mp3 = tmp_dir / f"{slug}.mp3"
        m4a = music_dir / f"{slug}.m4a"
        if not mp3.exists() or mp3.stat().st_size < 10_000:
            req = urllib.request.Request(
                t["downloadUrl"],
                headers={"User-Agent": "SalsaStudioBot/1.0 (https://github.com/markoboger; educational salsa project)"},
            )
            with urllib.request.urlopen(req, timeout=60) as r, open(mp3, "wb") as f:
                f.write(r.read())
            time.sleep(0.5)
        if not m4a.exists() or m4a.stat().st_size < 10_000:
            subprocess.run(
                [
                    "ffmpeg", "-y", "-v", "error", "-i", str(mp3), "-vn",
                    "-c:a", "aac", "-b:a", "128k", "-ar", "44100", "-ac", "2",
                    "-movflags", "+faststart", str(m4a),
                ],
                check=True,
            )
        y, sr = decode_audio_mono(m4a)
        grid = analyze_song_groove(y, sr)
        entry = {
            "id": slug,
            "title": t["title"],
            "artist": t["artist"],
            "style": t["style"],
            "license": t["license"],
            "licenseUrl": t["licenseUrl"],
            "sourceUrl": t["sourceUrl"],
            "attribution": t["attribution"],
            "audio": f"music/{slug}.m4a",
            **grid,
        }
        songs_out.append(entry)
        print(
            f"SONG {slug}: {entry['bpm']} BPM | groove={entry['grooveStartSec']}-{entry['grooveEndSec']}s | "
            f"dur={entry['durationSec']}s | conf={entry['downbeatConfidence']} | {m4a.stat().st_size // 1024}KB"
        )

    manifest = {"version": 1, "songs": songs_out}
    (music_dir / "songs.json").write_text(json.dumps(manifest, indent=2) + chr(10), encoding="utf-8")
    return manifest


def _process_one_clip(cid: str, entry: dict, orico_clips: Path, public_dir: Path, force: bool) -> tuple[str, dict | None, str | None]:
    src_mp4, _ = resolve_source_video(entry, orico_clips)
    if not src_mp4.exists():
        return cid, None, f"missing source MP4: {src_mp4}"
    rel = clip_audio_relpath(entry)
    out_m4a = public_dir / rel
    start_sec = float(entry.get("startSec") or 0.0)
    dur_sec = float(entry.get("durationSeconds") or 0.0)
    if dur_sec <= 0.1:
        return cid, None, f"invalid durationSeconds: {dur_sec}"
    try:
        if force or not out_m4a.exists() or out_m4a.stat().st_size < 1024:
            extract_clip_m4a(src_mp4, start_sec, dur_sec, out_m4a)
        y, sr = decode_audio_mono(out_m4a)
        grid = analyze_beat_grid(y, sr)
        return cid, {"audio": rel, "batch": entry.get("batch", ""), **grid}, None
    except Exception as exc:
        return cid, None, str(exc)


def prepare_clip_audio(
    index_path: Path = DEFAULT_PROMPTHMR_INDEX,
    orico_clips: Path = DEFAULT_ORICO_CLIPS,
    out_dir: Path = DEFAULT_VIDEO_AUDIO_DIR,
    workers: int = 6,
    force: bool = False,
) -> dict:
    public_dir = REPO_ROOT / "web/public"
    out_dir.mkdir(parents=True, exist_ok=True)
    clips_index = json.loads(index_path.read_text(encoding="utf-8"))["clips"]

    results: dict[str, dict] = {}
    failures: list[dict[str, str]] = []

    with ThreadPoolExecutor(max_workers=workers) as pool:
        futs = [
            pool.submit(_process_one_clip, cid, entry, orico_clips, public_dir, force)
            for cid, entry in sorted(clips_index.items())
        ]
        done = 0
        for fut in as_completed(futs):
            cid, meta, err = fut.result()
            done += 1
            if meta is not None:
                results[cid] = meta
            else:
                failures.append({"id": cid, "reason": err or "unknown"})
            if done % 50 == 0 or done == len(clips_index):
                print(f"CLIPS {done}/{len(clips_index)} (ok={len(results)}, fail={len(failures)})", flush=True)

    # Also analyze the 6 existing Library of Dance GVHMR audio files
    for take_key, rel_audio in LIBRARY_OF_DANCE_TAKES:
        p = public_dir / rel_audio
        if p.exists():
            y, sr = decode_audio_mono(p)
            grid = analyze_beat_grid(y, sr)
            results[take_key] = {"audio": rel_audio, "batch": "library_of_dance_gvhmr", **grid}
        else:
            failures.append({"id": take_key, "reason": f"missing {p}"})

    manifest = {
        "version": 1,
        "generatedAt": time.strftime("%Y-%m-%dT%H:%M:%S%z"),
        "clipCount": len(results),
        "failureCount": len(failures),
        "failures": failures,
        "clips": dict(sorted(results.items())),
    }
    (out_dir / "manifest.json").write_text(json.dumps(manifest, indent=2) + chr(10), encoding="utf-8")
    return manifest


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Prepare Salsa Studio clip audio and open salsa songs")
    ap.add_argument("--songs", action="store_true", help="Download, transcode, and analyze open salsa songs")
    ap.add_argument("--clips", action="store_true", help="Extract and analyze original video audio for all clips")
    ap.add_argument("--workers", type=int, default=6, help="Parallel worker count for clip extraction")
    ap.add_argument("--force", action="store_true", help="Re-extract existing .m4a files")
    args = ap.parse_args(argv)
    if not args.songs and not args.clips:
        args.songs = True
        args.clips = True
    if args.songs:
        prepare_open_songs()
    if args.clips:
        m = prepare_clip_audio(workers=args.workers, force=args.force)
        print(f"Wrote manifest with {m['clipCount']} clips and {m['failureCount']} failures.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
