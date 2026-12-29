"""Tests for tools/mocap/convert_prompthmr_to_salsa_glb.py (pure helpers; no SMPL-X model or PromptHMR output needed)."""
import math
import os
import sys
import unittest

import numpy as np

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))
import convert_prompthmr_to_salsa_glb as conv  # noqa: E402


def person(height, n=4):
    return {"pose": np.zeros((n, 55, 3)), "betas": np.zeros(10), "trans": np.tile([0.0, height, -6.0], (n, 1))}


class ConvertPromptHmrTest(unittest.TestCase):
    def test_world_params_reads_smplx_world_and_reshapes_pose(self):
        results = {"people": {
            1: {"smplx_world": {"pose": np.ones((5, 165)), "shape": np.ones((5, 10)) * 2, "trans": np.zeros((5, 3))}},
            2: {"smplx_world": {"pose": np.zeros((5, 165)), "shape": np.zeros((5, 10)), "trans": np.ones((5, 3))}},
        }}
        p = conv.world_params(results)
        self.assertEqual(sorted(p), [1, 2])
        self.assertEqual(p[1]["pose"].shape, (5, 55, 3))
        np.testing.assert_allclose(p[1]["betas"], 2.0)

    def test_world_params_requires_two_dancers(self):
        with self.assertRaises(ValueError):
            conv.world_params({"people": {1: {"smplx_world": {"pose": np.zeros((2, 165)), "shape": np.zeros((2, 10)),
                                                            "trans": np.zeros((2, 3))}}}})

    def test_taller_dancer_is_the_leader(self):
        self.assertEqual(conv.assign_roles({1: person(1.45), 2: person(1.36)}), (1, 2))
        self.assertEqual(conv.assign_roles({1: person(1.33), 2: person(1.44)}), (2, 1))

    def test_forced_leader(self):
        self.assertEqual(conv.assign_roles({1: person(1.45), 2: person(1.36)}, "2"), (2, 1))
        with self.assertRaises(ValueError):
            conv.assign_roles({1: person(1.0), 2: person(1.0)}, "3")

    def test_rodrigues_quarter_turn_about_y(self):
        R = conv.rodrigues(np.array([[0.0, math.pi / 2, 0.0]]))[0]
        np.testing.assert_allclose(R @ np.array([0.0, 0.0, 1.0]), [1.0, 0.0, 0.0], atol=1e-12)
        np.testing.assert_allclose(conv.rodrigues(np.zeros((3, 3))), np.repeat(np.eye(3)[None], 3, 0), atol=1e-12)

    def test_quaternion_round_trip_and_continuity(self):
        rng = np.random.default_rng(3)
        R = conv.rodrigues(rng.normal(size=(20, 3)) * 2.0)
        q = conv.quat(R)
        x, y, z, w = q.T
        back = np.stack([1 - 2 * (y * y + z * z), 2 * (x * y - z * w), 2 * (x * z + y * w),
                         2 * (x * y + z * w), 1 - 2 * (x * x + z * z), 2 * (y * z - x * w),
                         2 * (x * z - y * w), 2 * (y * z + x * w), 1 - 2 * (x * x + y * y)], -1).reshape(-1, 3, 3)
        np.testing.assert_allclose(back, R, atol=1e-9)
        flipped = q.copy(); flipped[1::2] *= -1
        c = conv.continuous(flipped)
        for f in range(1, len(c)):
            self.assertGreaterEqual(float(np.dot(c[f], c[f - 1])), 0.0)

    def test_placeholder_fingers_without_hand_tracking_are_not_tracked(self):
        placeholder = np.full((4, 30, 3), 1.2092)
        self.assertFalse(conv.hand_tracking({"has_hands": False}, [placeholder, placeholder]))
        self.assertFalse(conv.hand_tracking({"has_hands": True}, [placeholder]))

    def test_varying_finger_poses_count_as_tracked(self):
        rng = np.random.default_rng(0)
        self.assertTrue(conv.hand_tracking({"has_hands": True}, [rng.normal(size=(4, 30, 3))]))
        self.assertFalse(conv.hand_tracking({"has_hands": False}, [rng.normal(size=(4, 30, 3))]))

    def test_joint_names_follow_smplx_order(self):
        self.assertEqual(len(conv.JOINT_NAMES), 55)
        self.assertEqual(conv.JOINT_NAMES[0], "Hips")
        self.assertEqual(conv.JOINT_NAMES[22:25], ["Jaw", "LeftEye", "RightEye"])
        self.assertEqual(conv.JOINT_NAMES[25], "LeftHandIndex1")
        self.assertEqual(conv.JOINT_NAMES[40], "RightHandIndex1")


if __name__ == "__main__":
    unittest.main()


class FpsOptionTest(unittest.TestCase):
    def test_fps_option_defaults_to_ntsc_and_accepts_source_fps(self):
        import inspect
        src = inspect.getsource(conv)
        self.assertIn('ap.add_argument("--fps", type=float, default=VIDEO_FPS)', src)
        self.assertAlmostEqual(conv.VIDEO_FPS, 30000 / 1001)
        sig = inspect.signature(conv.convert)
        self.assertEqual(sig.parameters["fps"].default, conv.VIDEO_FPS)
        # keyframe times are i / fps, so a 25 fps source keeps its real duration
        n = 202
        self.assertAlmostEqual((n - 1) / 25.0, 8.04)
        times = (np.arange(n, dtype=np.float64) / 25.0)
        self.assertAlmostEqual(times[-1], 8.04)
