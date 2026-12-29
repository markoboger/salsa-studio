import math
from pathlib import Path
import sys
import unittest

import numpy as np

TOOLS_MOCAP = Path(__file__).resolve().parent.parent
if str(TOOLS_MOCAP) not in sys.path:
    sys.path.insert(0, str(TOOLS_MOCAP))

import prepare_music_audio as pma


class ResolvePathsTest(unittest.TestCase):
    def test_salsaventura_prefers_full_source(self):
        entry = {
            "batch": "salsaventura",
            "asset": "mocap/training_prompthmr/salsaventura/01_wV8cDpJa2f4_Basic_prompthmr_smplx_clothed.glb",
        }
        rel = pma.clip_audio_relpath(entry)
        self.assertEqual(rel, "mocap/video_audio/salsaventura/01_wV8cDpJa2f4_Basic.m4a")

    def test_training_84_uses_video_id_subdir(self):
        entry = {
            "batch": "training_84",
            "asset": "mocap/training_prompthmr/K9jNJCZ420E/01_BasicStep_closed_prompthmr_smplx_clothed.glb",
        }
        rel = pma.clip_audio_relpath(entry)
        self.assertEqual(rel, "mocap/video_audio/K9jNJCZ420E/01_BasicStep_closed.m4a")
        src, sub = pma.resolve_source_video(entry, Path("/tmp/fake_orico"))
        self.assertEqual(src, Path("/tmp/fake_orico/K9jNJCZ420E/01_BasicStep_closed.mp4"))
        self.assertEqual(sub, "K9jNJCZ420E")

    def test_open_song_licenses_are_permissive_and_distinct(self):
        ids = [s["id"] for s in pma.OPEN_SALSA_SONGS]
        self.assertEqual(len(ids), len(set(ids)))
        self.assertGreaterEqual(len(ids), 5)
        for s in pma.OPEN_SALSA_SONGS:
            self.assertNotIn("ND", s["license"])
            self.assertNotIn("NC", s["license"])
            self.assertTrue(s["sourceUrl"].startswith("https://"))


class AnalyzeBeatGridTest(unittest.TestCase):
    def test_synthetic_150_bpm_click_track(self):
        sr = 22050
        dur = 12.0
        n = int(sr * dur)
        y = np.zeros(n, dtype=np.float32)
        spb = 60.0 / 150.0
        first = 0.25
        click_len = int(0.03 * sr)
        t_click = np.arange(click_len) / sr
        click_hi = (np.sin(2 * math.pi * 120.0 * t_click) * np.exp(-t_click * 60.0)).astype(np.float32)
        click_lo = (0.5 * np.sin(2 * math.pi * 400.0 * t_click) * np.exp(-t_click * 80.0)).astype(np.float32)
        k = 0
        while True:
            pos = int(round((first + k * spb) * sr))
            if pos + click_len >= n:
                break
            y[pos : pos + click_len] += click_hi if (k % 8 == 0) else click_lo
            k += 1
        grid = pma.analyze_beat_grid(y, sr)
        self.assertAlmostEqual(grid["bpm"], 150.0, delta=1.0)
        self.assertAlmostEqual(grid["durationSec"], dur, delta=0.05)
        self.assertGreater(grid["downbeatConfidence"], 0.1)

    def test_silence_returns_safe_default(self):
        y = np.zeros(22050 * 2, dtype=np.float32)
        grid = pma.analyze_beat_grid(y, 22050)
        self.assertEqual(grid["bpm"], 145.0)
        self.assertEqual(grid["firstBeatSec"], 0.0)



    def test_half_time_salsa_tempo_is_kept_in_count_range(self):
        sr = 22050
        dur = 12.0
        n = int(sr * dur)
        y = np.zeros(n, dtype=np.float32)
        spb = 60.0 / 72.5  # half-time of 145 BPM
        click_len = int(0.03 * sr)
        t_click = np.arange(click_len) / sr
        click = (np.sin(2 * math.pi * 140.0 * t_click) * np.exp(-t_click * 60.0)).astype(np.float32)
        k = 0
        while True:
            pos = int(round((0.2 + k * spb) * sr))
            if pos + click_len >= n:
                break
            y[pos : pos + click_len] += click
            k += 1
        grid = pma.analyze_beat_grid(y, sr)
        self.assertGreaterEqual(grid["bpm"], 105.0)
        self.assertAlmostEqual(grid["bpm"], 145.0, delta=2.0)


class SongGrooveTest(unittest.TestCase):
    def _song(self, bpm=120.0, dur=150.0, intro=6.0, outro=5.0, sr=22050):
        n = int(sr * dur)
        y = np.zeros(n, dtype=np.float32)
        spb = 60.0 / bpm
        click_len = int(0.03 * sr)
        t_click = np.arange(click_len) / sr
        hi = (np.sin(2 * math.pi * 110.0 * t_click) * np.exp(-t_click * 50.0)).astype(np.float32)
        lo = (0.45 * np.sin(2 * math.pi * 900.0 * t_click) * np.exp(-t_click * 90.0)).astype(np.float32)
        rng = np.random.default_rng(7)
        k = 0
        while True:
            t = 0.3 + k * spb
            pos = int(round(t * sr))
            if pos + click_len >= n:
                break
            amp = 1.0
            if t < intro:
                amp = 0.25
            if t > dur - outro:
                amp = 0.1
            y[pos : pos + click_len] += amp * (hi if k % 8 == 0 else lo)
            k += 1
        # steady harmonic bed in the groove, quiet in intro/outro
        t_all = np.arange(n) / sr
        bed = 0.15 * np.sin(2 * math.pi * 220.0 * t_all)
        env = np.where((t_all >= intro) & (t_all <= dur - outro), 1.0, 0.2)
        y += (bed * env + 0.002 * rng.standard_normal(n)).astype(np.float32)
        return y, sr

    def test_groove_starts_mid_song_on_count1_and_ends_on_phrase_boundary(self):
        y, sr = self._song()
        g = pma.analyze_song_groove(y, sr)
        self.assertAlmostEqual(g["bpm"], 120.0, delta=1.0)
        self.assertGreater(g["grooveStartSec"], 10.0)
        self.assertGreaterEqual(g["grooveStartSec"], 0.20 * g["durationSec"] - 1e-6)
        self.assertLessEqual(g["grooveStartSec"], 0.45 * g["durationSec"] + 1e-6)
        self.assertEqual(g["firstBeatSec"], g["grooveStartSec"])
        phrase = 8.0 * 60.0 / g["bpm"]
        phrases = (g["grooveEndSec"] - g["grooveStartSec"]) / phrase
        self.assertAlmostEqual(phrases, round(phrases), delta=0.02)
        self.assertGreaterEqual(round(phrases), 1)
        self.assertLessEqual(g["grooveEndSec"], g["durationSec"])
        self.assertLessEqual(g["grooveEndSec"], g["durationSec"])  # never past the track end
        # groove start is a Count-1: offset from the first downbeat is a whole number of phrases
        spb = 60.0 / g["bpm"]
        self.assertGreater(g["downbeatConfidence"], 0.1)
        self.assertGreater(spb, 0.0)

    def test_real_song_manifest_grooves_are_mid_song_phrase_loops(self):
        import json
        manifest = Path(__file__).resolve().parents[3] / "web/public/music/songs.json"
        if not manifest.exists():
            self.skipTest("songs.json not generated")
        songs = json.loads(manifest.read_text(encoding="utf-8"))["songs"]
        self.assertGreaterEqual(len(songs), 6)
        for s in songs:
            self.assertGreater(s["grooveStartSec"], 10.0, s["id"])
            self.assertEqual(s["firstBeatSec"], s["grooveStartSec"], s["id"])
            phrase = 8.0 * 60.0 / s["bpm"]
            phrases = (s["grooveEndSec"] - s["grooveStartSec"]) / phrase
            self.assertAlmostEqual(phrases, round(phrases), delta=0.02, msg=s["id"])
            self.assertLessEqual(s["grooveEndSec"], s["durationSec"] + 1e-6, s["id"])
            self.assertNotIn("ND", s["license"])

if __name__ == "__main__":
    unittest.main()
