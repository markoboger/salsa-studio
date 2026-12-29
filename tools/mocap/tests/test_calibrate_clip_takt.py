"""Tests for tools/mocap/calibrate_clip_takt.py and the shipped web/public/mocap/clip_takt.json."""
from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
import calibrate_clip_takt as cct  # noqa: E402

ROOT = HERE.parents[2]
TAKT = ROOT / "web" / "public" / "mocap" / "clip_takt.json"


class ChooseCountPulseTest(unittest.TestCase):
    def setUp(self):
        self.grid = np.arange(60.0, 230.0, 0.5)

    def curve(self, peaks):
        c = np.zeros_like(self.grid) + 0.01
        for bpm, h in peaks:
            c += h * np.exp(-0.5 * ((self.grid - bpm) / 1.0) ** 2)
        return c

    def test_promotes_two_thirds_pulse_to_count_pulse(self):
        bpm, why = cct.choose_count_pulse(self.grid, self.curve([(127.0, 1.0), (190.5, 0.8)]))
        self.assertAlmostEqual(bpm, 190.5, delta=0.6)
        self.assertIn("1.5x", why)

    def test_keeps_strongest_when_faster_partner_is_weak(self):
        bpm, why = cct.choose_count_pulse(self.grid, self.curve([(145.0, 1.0), (217.5, 0.2)]))
        self.assertAlmostEqual(bpm, 145.0, delta=0.6)
        self.assertEqual(why, "strongest autocorrelation peak")


class CountOneVotesTest(unittest.TestCase):
    def test_leader_steps_vote_for_count_one(self):
        spb, phase = 0.32, 0.10
        t1 = phase + 3 * spb  # a Count 1
        steps = []
        for bar in range(4):
            b = t1 + bar * 8 * spb
            steps += [(b, "Left", 0.3), (b + 2 * spb, "Left", -0.3),
                      (b + 4 * spb, "Right", -0.3), (b + 6 * spb, "Right", 0.3)]
        res, conf, n = cct.count_one_votes(steps, phase, spb)
        d = min(abs(res - 3.0), 8 - abs(res - 3.0))
        self.assertLess(d, 0.05)
        self.assertGreater(conf, 0.95)
        self.assertEqual(n, 16)

    def test_no_votes_without_steps(self):
        res, conf, n = cct.count_one_votes([], 0.0, 0.3)
        self.assertIsNone(res)
        self.assertEqual(n, 0)


class ShippedManifestTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.data = json.loads(TAKT.read_text())

    def test_all_283_clips_calibrated(self):
        clips = self.data["clips"]
        self.assertEqual(len(clips), 283)
        for cid, c in clips.items():
            self.assertTrue(cid.startswith("yt:"), cid)
            self.assertGreaterEqual(c["sourceBpm"], 100.0, cid)
            self.assertLessEqual(c["sourceBpm"], 215.0, cid)
            self.assertGreaterEqual(c["firstCountAt"], 0.0, cid)
            self.assertGreaterEqual(c["bars"], 1, cid)
            self.assertAlmostEqual(c["secondsPerCount"], 60.0 / c["sourceBpm"], places=3, msg=cid)
            self.assertEqual(c["tempoSource"], "music", cid)

    def test_count_one_is_not_the_video_start(self):
        firsts = [c["firstCountAt"] for c in self.data["clips"].values()]
        self.assertGreaterEqual(sum(f > 0.05 for f in firsts), 270)

    def test_takes_are_only_listed_for_verification(self):
        takes = self.data["takesVerification"]
        self.assertEqual(len(takes), 6)
        self.assertFalse(set(takes) & set(self.data["clips"]))
        for tid, t in takes.items():
            self.assertLess(abs(t["sourceBpm"] / t["knownSourceBpm"] - 1.0), 0.02, tid) if "knownSourceBpm" in t else None


if __name__ == "__main__":
    unittest.main()
