"""Tests for tools/mocap/foot_smoothing.py and its CLI integration in convert_prompthmr_to_salsa_glb.py."""
import math
import os
import sys
import unittest

import numpy as np

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))
import foot_smoothing as fs  # noqa: E402
import convert_prompthmr_to_salsa_glb as conv  # noqa: E402


def rot_angle_deg(A, B):
    c = (np.trace(A.T @ B) - 1.0) / 2.0
    return math.degrees(math.acos(float(np.clip(c, -1.0, 1.0))))


class OneEuroTest(unittest.TestCase):
    def test_constant_signal_stays_constant(self):
        x = np.full(50, 0.3)
        np.testing.assert_allclose(fs.one_euro(x, 25.0, 1.0, 0.5), x, atol=1e-12)

    def test_stationary_jitter_is_reduced_strongly(self):
        rng = np.random.default_rng(1)
        x = rng.normal(scale=0.005, size=400)
        y = fs.one_euro(x, 25.0, 0.8, 0.0)
        self.assertLess(np.std(np.diff(y)), 0.35 * np.std(np.diff(x)))

    def test_fast_motion_has_little_lag(self):
        t = np.arange(200) / 25.0
        x = 1.5 * t                                   # 1.5 m/s ramp
        slow = fs.one_euro(x, 25.0, 0.5, 0.0)
        adaptive = fs.one_euro(x, 25.0, 0.5, 5.0)
        lag_slow = np.mean(x[50:] - slow[50:])
        lag_adaptive = np.mean(x[50:] - adaptive[50:])
        self.assertGreater(lag_slow, 0.0)
        self.assertLess(lag_adaptive, 0.5 * lag_slow)

    def test_output_is_finite_and_deterministic(self):
        rng = np.random.default_rng(2)
        x = np.cumsum(rng.normal(size=(300, 3)) * 0.01, axis=0)
        a = fs.one_euro(x, 25.0, 1.5, 0.6)
        b = fs.one_euro(x, 25.0, 1.5, 0.6)
        self.assertTrue(np.all(np.isfinite(a)))
        np.testing.assert_array_equal(a, b)
        # the filter never overshoots the range of a monotone input
        ramp = np.linspace(0, 1, 100)
        y = fs.one_euro(ramp, 25.0, 1.0, 0.2)
        self.assertTrue(np.all(y <= ramp + 1e-12))

    def test_rotation_smoothing_keeps_rotations_and_reduces_jitter(self):
        rng = np.random.default_rng(3)
        base = conv.rodrigues(np.tile([0.2, 1.0, -0.3], (300, 1)))
        noise = conv.rodrigues(rng.normal(scale=0.03, size=(300, 3)))
        R = np.einsum("fij,fjk->fik", base, noise)
        S = fs.smooth_rotations(R, 25.0, 1.0, 0.0)
        for m in S[::37]:
            np.testing.assert_allclose(m @ m.T, np.eye(3), atol=1e-9)
            self.assertAlmostEqual(float(np.linalg.det(m)), 1.0, places=9)
        jit_in = np.mean([rot_angle_deg(R[i], R[i + 1]) for i in range(len(R) - 1)])
        jit_out = np.mean([rot_angle_deg(S[i], S[i + 1]) for i in range(len(S) - 1)])
        self.assertLess(jit_out, 0.6 * jit_in)
        # stays close to the original rotations (no drift, no flips)
        self.assertLess(max(rot_angle_deg(S[i], R[i]) for i in range(len(R))), 8.0)

    def test_rotation_smoothing_handles_angles_near_pi(self):
        aa = np.stack([np.linspace(3.0, 3.3, 60), np.zeros(60), np.zeros(60)], 1)
        R = conv.rodrigues(aa)
        S = fs.smooth_rotations(R, 25.0)
        self.assertLess(max(rot_angle_deg(S[i], R[i]) for i in range(len(R))), 5.0)


class TwoBoneIKTest(unittest.TestCase):
    hip = np.array([0.0, 0.9, 0.0])
    knee = np.array([0.0, 0.5, 0.06])
    ankle = np.array([0.0, 0.1, 0.0])

    def lengths(self):
        return np.linalg.norm(self.knee - self.hip), np.linalg.norm(self.ankle - self.knee)

    def test_reachable_target_is_reached_exactly_and_bone_lengths_stay(self):
        target = np.array([0.05, 0.2, 0.08])
        k, a, d = fs.solve_two_bone(self.hip, self.knee, self.ankle, target)
        L1, L2 = self.lengths()
        np.testing.assert_allclose(a, target, atol=1e-9)
        self.assertAlmostEqual(float(np.linalg.norm(k - self.hip)), float(L1), places=9)
        self.assertAlmostEqual(float(np.linalg.norm(a - k)), float(L2), places=9)

    def test_pole_direction_is_preserved(self):
        target = np.array([0.0, 0.15, 0.0])
        k, a, d = fs.solve_two_bone(self.hip, self.knee, self.ankle, target)
        # original knee is in front (+z); the solved knee must stay in front, never flip backwards
        self.assertGreater(k[2], 0.0)
        knee_back = self.knee * np.array([1, 1, -1])
        k2, _, _ = fs.solve_two_bone(self.hip, knee_back, self.ankle, target)
        self.assertLess(k2[2], 0.0)

    def test_unreachable_target_is_clamped_without_hyperextension(self):
        L1, L2 = self.lengths()
        target = self.hip + np.array([0.0, -3.0, 0.0])
        k, a, d = fs.solve_two_bone(self.hip, self.knee, self.ankle, target)
        self.assertLessEqual(float(np.linalg.norm(a - self.hip)), fs.MAX_EXTENSION * (L1 + L2) + 1e-9)
        self.assertTrue(np.all(np.isfinite(k)) and np.all(np.isfinite(a)))
        # direction toward the target is kept
        direction = (a - self.hip) / np.linalg.norm(a - self.hip)
        np.testing.assert_allclose(direction, [0.0, -1.0, 0.0], atol=1e-9)

    def test_target_at_hip_and_straight_leg_give_no_nan(self):
        for target in (self.hip.copy(), self.hip + np.array([0.0, -0.8, 0.0])):
            knee = self.hip + (self.ankle - self.hip) * 0.5   # perfectly straight leg: no pole
            k, a, d = fs.solve_two_bone(self.hip, knee, self.hip + np.array([0.0, -0.8, 0.0]), target)
            self.assertTrue(np.all(np.isfinite(k)) and np.all(np.isfinite(a)))

    def test_rotation_between(self):
        a = np.array([0.0, -1.0, 0.0]); b = np.array([0.3, -0.5, 0.2])
        R = fs.rotation_between(a, b)
        np.testing.assert_allclose(R @ (a / np.linalg.norm(a)), b / np.linalg.norm(b), atol=1e-9)
        np.testing.assert_allclose(fs.rotation_between(a, a), np.eye(3), atol=1e-12)
        R = fs.rotation_between(a, -a)
        np.testing.assert_allclose(R @ a, -a, atol=1e-9)


class ContactTest(unittest.TestCase):
    def test_stance_detects_low_slow_foot_and_not_the_lifted_one(self):
        N = 100
        y = np.full(N, 0.01)
        y[40:60] = 0.06                      # lifted
        other = np.full(N, 0.05)
        xz = np.zeros((N, 2))
        s = fs.FootSmoothSettings(fps=25.0)
        mask, speed = fs.detect_stance(y, xz, 25.0, s, other)
        self.assertTrue(mask[:35].all())
        self.assertFalse(mask[45:55].any())
        self.assertTrue(mask[65:].all())

    def test_contact_weights_are_continuous_and_full_inside(self):
        mask = np.zeros(60, dtype=bool)
        mask[20:40] = True
        w = fs.contact_weights(mask, 4)
        self.assertTrue(np.all(w[20:40] == 1.0))
        self.assertEqual(w[10], 0.0)
        self.assertEqual(w[50], 0.0)
        self.assertTrue(np.all(np.diff(w[14:21]) >= -1e-12))
        self.assertTrue(np.all(np.diff(w[39:46]) <= 1e-12))
        self.assertLess(np.max(np.abs(np.diff(w))), 0.5)
        self.assertTrue(np.all((w >= 0) & (w <= 1)))


class CliTest(unittest.TestCase):
    def test_foot_smooth_is_off_by_default_and_switchable(self):
        import inspect
        sig = inspect.signature(conv.convert)
        self.assertIs(sig.parameters["foot_smooth"].default, False)
        src = inspect.getsource(conv.main)
        self.assertIn('"--foot-smooth"', src)
        self.assertIn('"--no-foot-smooth"', src)
        self.assertIn("default=False", src)


MODEL = conv.DEFAULT_MODEL


@unittest.skipUnless(os.path.exists(MODEL), "SMPL-X model not available")
class DancerSmoothingTest(unittest.TestCase):
    def synthetic(self):
        model = conv.Smplx(MODEL)
        N = 120
        betas = np.zeros(10)
        v, Jr = model.shaped(betas)
        pose = np.zeros((N, 55, 3))
        t = np.arange(N)
        # left knee bends periodically, right leg stays straight-ish; small jitter everywhere
        pose[:, 4, 0] = 0.4 + 0.3 * np.sin(2 * np.pi * t / 25.0)
        rng = np.random.default_rng(4)
        pose[:, fs.LEG_JOINTS] += rng.normal(scale=0.01, size=(N, len(fs.LEG_JOINTS), 3))
        local = conv.rodrigues(pose)
        pelvis = np.tile(Jr[0], (N, 1))
        G, P = model.fk(local, Jr, pelvis)
        pelvis[:, 1] += -P[:, conv.FOOT_JOINTS, 1].min() + 0.02   # feet ~2 cm above the floor
        return model, local, pelvis, v, Jr

    def test_smoothing_grounds_stance_feet_without_nan_or_penetration(self):
        model, local, pelvis, v, Jr = self.synthetic()
        l2, p2, rep = fs.smooth_dancer(model, local, pelvis, v, Jr, 25.0)
        self.assertTrue(np.all(np.isfinite(l2)) and np.all(np.isfinite(p2)))
        G, P = model.fk(l2, Jr, p2)
        self.assertTrue(np.all(np.isfinite(P)))
        # legs are not stretched: bone lengths unchanged
        for side, J in fs.LEGS.items():
            L = np.linalg.norm(P[:, J["knee"]] - P[:, J["hip"]], axis=1)
            self.assertAlmostEqual(float(L.max() - L.min()), 0.0, places=9)
        self.assertIn("pelvisDropCm", rep)

    def test_input_arrays_are_not_modified(self):
        model, local, pelvis, v, Jr = self.synthetic()
        l0, p0 = local.copy(), pelvis.copy()
        fs.smooth_dancer(model, local, pelvis, v, Jr, 25.0)
        np.testing.assert_array_equal(local, l0)
        np.testing.assert_array_equal(pelvis, p0)


if __name__ == "__main__":
    unittest.main()
