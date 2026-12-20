"""Strict video-level train/validation splitting (zero same-video leakage).

All bars, both dancer roles, and any augmented copies of a video share the same video_id
and are strictly grouped together. Works for 4 clips (LeaveOneGroupOut) and scales cleanly
to 88+ videos (GroupKFold with configurable folds or stratified video-level holdout).
"""

from __future__ import annotations

from typing import List, Sequence, Tuple

import numpy as np


def verify_no_video_leakage(
    video_ids: Sequence[str],
    train_idx: Sequence[int],
    val_idx: Sequence[int],
) -> None:
    """Assert that no video_id appears in both train_idx and val_idx."""
    train_vids = {video_ids[i] for i in train_idx}
    val_vids = {video_ids[i] for i in val_idx}
    overlap = train_vids & val_vids
    if overlap:
        raise AssertionError(f"Video-level split leakage detected! Overlapping video_ids: {sorted(overlap)}")
    if len(train_idx) == 0 or len(val_idx) == 0:
        raise ValueError("Both train and validation splits must be non-empty.")


def video_level_kfold(
    video_ids: Sequence[str],
    n_splits: int = 5,
    seed: int = 42,
) -> List[Tuple[np.ndarray, np.ndarray]]:
    """Deterministic video-level GroupKFold / LeaveOneGroupOut splits.

    - When unique videos <= n_splits: falls back to LeaveOneGroupOut (1 video per val fold).
    - When unique videos > n_splits (e.g. 88 videos): assigns entire videos evenly across
      n_splits folds using a seeded shuffle so every video is held out exactly once.
    """
    unique_vids = sorted(set(video_ids))
    n_videos = len(unique_vids)
    if n_videos < 2:
        raise ValueError(f"Need at least 2 distinct videos for video-level splitting, got {n_videos}.")

    k = min(max(2, n_splits), n_videos)
    rng = np.random.default_rng(seed)
    shuffled = list(unique_vids)
    rng.shuffle(shuffled)

    # Distribute videos across k folds as evenly as possible
    folds: List[set[str]] = [set() for _ in range(k)]
    for i, vid in enumerate(shuffled):
        folds[i % k].add(vid)

    splits: List[Tuple[np.ndarray, np.ndarray]] = []
    vid_arr = np.asarray(video_ids)
    for val_set in folds:
        val_mask = np.isin(vid_arr, list(val_set))
        val_idx = np.where(val_mask)[0]
        train_idx = np.where(~val_mask)[0]
        verify_no_video_leakage(video_ids, train_idx, val_idx)
        splits.append((train_idx, val_idx))
    return splits


def video_level_holdout(
    video_ids: Sequence[str],
    val_fraction: float = 0.2,
    seed: int = 42,
) -> Tuple[np.ndarray, np.ndarray]:
    """Single strict video-level train/val holdout split (ideal for 88+ videos)."""
    unique_vids = sorted(set(video_ids))
    n_videos = len(unique_vids)
    if n_videos < 2:
        raise ValueError(f"Need at least 2 distinct videos for holdout split, got {n_videos}.")
    n_val = max(1, min(n_videos - 1, int(round(n_videos * val_fraction))))
    rng = np.random.default_rng(seed)
    shuffled = list(unique_vids)
    rng.shuffle(shuffled)
    val_vids = set(shuffled[:n_val])

    vid_arr = np.asarray(video_ids)
    val_mask = np.isin(vid_arr, list(val_vids))
    train_idx = np.where(~val_mask)[0]
    val_idx = np.where(val_mask)[0]
    verify_no_video_leakage(video_ids, train_idx, val_idx)
    return train_idx, val_idx
