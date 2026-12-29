"""Tests for the 3D-mocap mirror prep (tools/mocap/prepare_mirror_foreground.py), no detector needed."""

from __future__ import annotations

import numpy as np

from tools.mocap.prepare_mirror_foreground import mask_mirror_zone


def _frame() -> np.ndarray:
    rng = np.random.default_rng(0)
    img = rng.integers(0, 255, size=(54, 96, 3), dtype=np.uint8)
    img[:, 60:] = (10, 10, 200)  # "mirror" content on the right
    return img


def test_mask_mirror_zone_fills_everything_right_of_split() -> None:
    img = _frame()
    before_left = img[:, :55].copy()
    expected = np.median(img[:, :55].reshape(-1, 3), axis=0).astype(np.uint8)
    mask_mirror_zone(img, 55 / 96)
    assert np.array_equal(img[:, :55], before_left)
    assert np.all(img[:, 56:] == expected)
    assert not np.any(np.all(img[:, 56:] == (10, 10, 200), axis=2))


def test_mask_mirror_zone_split_one_is_noop() -> None:
    img = _frame()
    copy = img.copy()
    mask_mirror_zone(img, 1.0)
    assert np.array_equal(img, copy)
