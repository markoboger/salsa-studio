"""Tests for tools/mocap/salsaventura_beat_sync.py (timing, tempo octave, snapping, sections)."""
import os
import sys
import unittest

import numpy as np

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))
import salsaventura_beat_sync as bs  # noqa: E402


class TimingTest(unittest.TestCase):
    def test_catalog_start_is_used_and_includes_montage_offset(self):
        entry = {"startSec": 10.5, "durationSeconds": 36.48}
        man = {"demo_start_sec": 2.0}
        win = bs.audio_window(entry, man, 8.5)
        self.assertEqual(win["startSec"], 10.5)
        self.assertEqual(win["source"], "catalog.startSec")
        self.assertAlmostEqual(bs.trimmed_offset(win["startSec"], man["demo_start_sec"]), 8.5)

    def test_fallback_adds_montage_offset_to_demo_start(self):
        win = bs.audio_window({"durationSeconds": 36.48}, {"demo_start_sec": 2.0}, 8.5)
        self.assertEqual(win["startSec"], 10.5)
        self.assertEqual(win["source"], "demo_start_sec+montage_offset")

    def test_no_offset_keeps_demo_start(self):
        win = bs.audio_window({"startSec": 187.0, "durationSeconds": 44.96}, {"demo_start_sec": 187.0}, 0.0)
        self.assertEqual(win["startSec"], 187.0)
        self.assertEqual(bs.trimmed_offset(187.0, 187.0), 0.0)


class TempoTest(unittest.TestCase):
    def _cands(self, peaks):
        # peaks: list of (bpm, score). Build a smooth candidate curve.
        bpms = np.arange(60.0, 220.0, 0.25)
        scores = np.full_like(bpms, 0.2)
        for bpm, sc in peaks:
            scores += sc * np.exp(-0.5 * ((bpms - bpm) / 0.6) ** 2)
        return [(float(b), float(s), 0.0) for b, s in zip(bpms, scores)]

    def test_half_time_peak_is_doubled_into_count_range(self):
        choice = bs.choose_count_tempo(self._cands([(72.5, 4.0), (145.0, 3.8)]))
        self.assertAlmostEqual(choice["bpm"], 145.0, delta=0.6)
        self.assertIn("doubled", choice["reason"])

    def test_count_pulse_kept_when_it_is_strongest(self):
        choice = bs.choose_count_tempo(self._cands([(145.0, 4.0), (72.5, 2.0)]))
        self.assertAlmostEqual(choice["bpm"], 145.0, delta=0.6)

    def test_double_time_peak_is_halved_only_into_count_range(self):
        # 210 BPM halved is 105, below the salsa count range, so the peak is kept.
        choice = bs.choose_count_tempo(self._cands([(210.0, 4.0), (105.0, 3.0)]))
        self.assertAlmostEqual(choice["bpm"], 210.0, delta=0.6)
        # 216 BPM halved is 108, still below 120, same outcome.
        choice = bs.choose_count_tempo(self._cands([(216.0, 4.0)]))
        self.assertAlmostEqual(choice["bpm"], 216.0, delta=0.6)

    def test_beat_grid_covers_duration(self):
        beats = bs.beat_grid(120.0, 0.1, 2.0)
        np.testing.assert_allclose(beats[:4], [0.1, 0.6, 1.1, 1.6])
        self.assertLessEqual(beats[-1], 2.0 + 1e-6)


class SnapTest(unittest.TestCase):
    def test_nearest_errors_and_snap(self):
        beats = np.array([0.0, 0.5, 1.0, 1.5])
        events = [0.04, 0.46, 1.20]
        signed = bs.nearest_errors(events, beats)
        np.testing.assert_allclose(signed, [-0.04, 0.04, -0.20])
        snapped = bs.snap_to_beats(events, beats)
        np.testing.assert_allclose(snapped, [0.0, 0.5, 1.0])
        stats = bs.error_stats(signed)
        self.assertEqual(stats["n"], 3)
        self.assertAlmostEqual(stats["medianMs"], 40.0, places=5)
        post = bs.error_stats(bs.nearest_errors(snapped, beats))
        self.assertEqual(post["medianMs"], 0.0)

    def test_constant_shift_recovers_systematic_offset(self):
        bpm = 120.0
        beats = bs.beat_grid(bpm, 0.0, 10.0)
        events = beats[2:-2] + 0.06
        shift, err = bs.best_constant_shift(events, beats, bpm)
        self.assertAlmostEqual(shift, 0.06, delta=0.005)
        self.assertLess(np.median(np.abs(err)), 0.005)

    def test_phase_concentration_high_when_locked(self):
        bpm = 145.0
        beats = bs.beat_grid(bpm, 0.2, 20.0)
        self.assertGreater(bs.phase_concentration(beats, bpm, 0.2), 0.99)
        rng = np.random.default_rng(0)
        self.assertLess(bs.phase_concentration(rng.uniform(0, 20, 400), bpm, 0.2), 0.2)


class DownbeatTest(unittest.TestCase):
    def test_downbeat_residue_follows_bass_accent(self):
        sr, hop = 22050, 128
        bpm, phase = 120.0, 0.0
        beats = bs.beat_grid(bpm, phase, 16.0)
        accent = np.zeros(int(16.0 * sr / hop) + 2)
        for i, t in enumerate(beats):
            if i % 8 == 3:
                accent[int(round(t * sr / hop))] = 5.0
            else:
                accent[int(round(t * sr / hop))] = 1.0
        db = bs.downbeat_phase(beats, accent, sr, hop)
        self.assertEqual(db["residue"], 3)
        self.assertGreater(db["confidence"], 0.5)


if __name__ == "__main__":
    unittest.main()
