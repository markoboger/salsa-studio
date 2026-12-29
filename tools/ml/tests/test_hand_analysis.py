"""Tests for 3D SMPL-X and 2D video handhold & hand-level analysis."""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np

from tools.ml.features import load_manifest
from tools.ml.hand_analysis import (
    HANDHOLD_CHOICES,
    HAND_LEVELS_ASC,
    analyze_clip_hands,
    classify_hand_level,
    classify_handhold_from_hands,
    mark_handhold_changes,
)
from tools.ml.video_hand_analysis import (
    classify_2d_hand_level,
    classify_2d_handhold,
    summarize_clip_frames,
)

REPO_ROOT = Path(__file__).resolve().parents[3]


def test_classify_all_seven_3d_handholds_and_none() -> None:
    far_l = np.array([2.0, 1.0, 2.0])
    far_f = np.array([-2.0, 1.0, -2.0])
    p_a = np.array([0.0, 1.1, 0.0])
    p_b = np.array([0.0, 1.3, 0.0])
    near_a = p_a + np.array([0.05, 0.0, 0.0])
    near_b = p_b + np.array([0.05, 0.0, 0.0])

    # LeftRight: Leader Left + Follower Right
    assert classify_handhold_from_hands(p_a, far_l, far_f, near_a)[0] == "LeftRight"
    # RightLeft: Leader Right + Follower Left
    assert classify_handhold_from_hands(far_l, p_a, near_a, far_f)[0] == "RightLeft"
    # RightRight: Leader Right + Follower Right
    assert classify_handhold_from_hands(far_l, p_a, far_f, near_a)[0] == "RightRight"
    # LeftLeft: Leader Left + Follower Left
    assert classify_handhold_from_hands(p_a, far_l, near_a, far_f)[0] == "LeftLeft"
    # BothHands: LR + RL
    assert classify_handhold_from_hands(p_a, p_b, near_b, near_a)[0] == "BothHands"
    # CrossHandsRightUp: RR above LL
    assert classify_handhold_from_hands(p_a, p_b, near_a, near_b)[0] == "CrossHandsRightUp"
    # CrossHandsLeftUp: LL above RR
    assert classify_handhold_from_hands(p_b, p_a, near_b, near_a)[0] == "CrossHandsLeftUp"
    # None when far apart
    assert classify_handhold_from_hands(p_a, p_a, far_f, far_f)[0] is None


def test_classify_all_seven_3d_hand_levels() -> None:
    hips, chest, shoulder, head, arm = 0.95, 1.35, 1.50, 1.72, 0.55
    assert classify_hand_level(0.95, hips, chest, shoulder, head, arm) == "Hip"
    assert classify_hand_level(1.15, hips, chest, shoulder, head, arm) == "SolarPlexus"
    assert classify_hand_level(1.35, hips, chest, shoulder, head, arm) == "Chest"
    assert classify_hand_level(1.44, hips, chest, shoulder, head, arm) == "ShoulderBlade"
    assert classify_hand_level(1.51, hips, chest, shoulder, head, arm) == "NeckShoulder"
    assert classify_hand_level(1.85, hips, chest, shoulder, head, arm) == "Halo"
    assert classify_hand_level(2.05, hips, chest, shoulder, head, arm) == "TopShelf"


def test_mark_handhold_changes_only_marks_transitions() -> None:
    seq = ["LeftLeft", "LeftLeft", None, "LeftLeft", "RightRight", "RightRight", "BothHands"]
    assert mark_handhold_changes(seq) == [True, False, False, False, True, False, True]


def test_classify_2d_handholds_levels_and_summary() -> None:
    a = {"leftWrist": [0.40, 0.50, 0.9], "rightWrist": [0.42, 0.55, 0.9], "root": [0.35, 0.35, 0.9], "neck": [0.35, 0.65, 0.9], "leftShoulder": [0.35, 0.65, 0.9], "nose": [0.35, 0.75, 0.9]}
    b = {"leftWrist": [0.43, 0.56, 0.9], "rightWrist": [0.41, 0.51, 0.9], "root": [0.55, 0.35, 0.9], "neck": [0.55, 0.65, 0.9], "leftShoulder": [0.55, 0.65, 0.9], "nose": [0.55, 0.75, 0.9]}
    assert classify_2d_handhold(a, b, torso_scale=0.30) == "BothHands"
    assert classify_2d_hand_level(0.35, 0.35, 0.65, 0.75) == "Hip"
    assert classify_2d_hand_level(0.83, 0.35, 0.65, 0.75) == "Halo"
    assert classify_2d_hand_level(0.98, 0.35, 0.65, 0.75) == "TopShelf"

    summary = summarize_clip_frames([
        {"t": 0.5, "people": [{"joints": a, "centerX": 0.35, "torsoHeight": 0.30}, {"joints": b, "centerX": 0.55, "torsoHeight": 0.30}]},
        {"t": 1.5, "people": [{"joints": a, "centerX": 0.35, "torsoHeight": 0.30}, {"joints": b, "centerX": 0.55, "torsoHeight": 0.30}]},
    ])
    assert len(summary["handHoldTransitions"]) == 1
    assert summary["handHoldTransitions"][0]["handHold"] == "BothHands"
    assert summary["dominantHandLevel"] in HAND_LEVELS_ASC


def test_real_glbs_and_exported_predictions_have_hand_analysis_for_all_six_videos() -> None:
    clips = load_manifest(REPO_ROOT / "tools/ml/clips_manifest.json", REPO_ROOT)
    assert len(clips) == 6
    basic_hands = analyze_clip_hands(clips[0])
    assert len(basic_hands) == clips[0].bars * 8 * 2
    for ha in basic_hands.values():
        assert ha.hand_hold is None or ha.hand_hold in HANDHOLD_CHOICES
        assert ha.hand_level in HAND_LEVELS_ASC

    pred_path = REPO_ROOT / "web/public/mocap/step_classifier_predictions.json"
    data = json.loads(pred_path.read_text(encoding="utf-8"))
    figs = {p["figure"] for p in data["predictions"]}
    assert len(figs) == 6
    for p in data["predictions"]:
        assert "handHold" in p and "handLevel" in p and "handHoldChanged" in p
        assert p["handHold"] == "None" or p["handHold"] in HANDHOLD_CHOICES
        assert p["handLevel"] in HAND_LEVELS_ASC

