"""Unit and integration tests for motion-based turn classification (turn_classifier.py)."""
import json
import os
import sys
import numpy as np
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, "..", ".."))
sys.path.insert(0, HERE)
import turn_classifier as tc  # noqa: E402


def _ramp_yaw(times, segments):
    """Build a synthetic unwrapped yaw curve from (t_start, t_end, delta_deg) segments."""
    y = np.zeros_like(times)
    for t0, t1, deg in segments:
        u = np.clip((times - t0) / max(1e-6, t1 - t0), 0.0, 1.0)
        # smoothstep
        s = u * u * (3.0 - 2.0 * u)
        y += deg * s
    return y


def test_sway_is_not_counted_as_turn():
    times = np.linspace(0.0, 8.0, 241)
    yaw = 25.0 * np.sin(2.0 * np.pi * times / 2.5)
    assert tc.detect_turns_from_yaw(times, yaw) == []


def test_half_full_1_5_and_multiple_turns():
    times = np.linspace(0.0, 16.0, 481)
    yaw = _ramp_yaw(times, [
        (1.0, 2.2, +180.0),   # half left
        (4.0, 5.4, -360.0),   # full right
        (7.5, 9.5, +540.0),   # 1.5 left
        (11.5, 14.0, -720.0), # multiple right
    ])
    evs = tc.detect_turns_from_yaw(times, yaw)
    assert len(evs) == 4
    assert [(e["direction"], e["amount"]) for e in evs] == [
        ("left", "half"),
        ("right", "full"),
        ("left", "1.5"),
        ("right", "multiple"),
    ]


def test_two_consecutive_half_turns_with_pause_stay_separate():
    times = np.linspace(0.0, 10.0, 301)
    yaw = _ramp_yaw(times, [(1.0, 2.2, +180.0), (5.0, 6.2, +180.0)])
    evs = tc.detect_turns_from_yaw(times, yaw)
    assert len(evs) == 2
    assert all(e["amount"] == "half" and e["direction"] == "left" for e in evs)


def test_classify_start_count_circular_bins():
    assert tc.classify_start_count(1.0) == 1
    assert tc.classify_start_count(1.8) == 1
    assert tc.classify_start_count(8.5) == 1
    assert tc.classify_start_count(2.5) == 3
    assert tc.classify_start_count(3.9) == 3
    assert tc.classify_start_count(4.3) == 5
    assert tc.classify_start_count(5.8) == 5
    assert tc.classify_start_count(6.6) == 7
    assert tc.classify_start_count(7.9) == 7


def test_youtube_timeline_matches_app_formula():
    fc, spc, bars = tc.youtube_timeline(10.0)
    assert fc == 0.0
    assert bars == 4  # 10 / (8 * 0.3125) = 4.0
    assert abs(spc - 10.0 / 32.0) < 1e-9


def test_generated_clip_turns_json_integrity():
    data = json.load(open(os.path.join(HERE, "clip_turns.json"), encoding="utf-8"))
    s = data["summary"]
    assert s["totalClips"] == 293
    assert s["analyzedClips"] == 289
    assert s["skippedClips"] == 4
    assert s["totalTurns"] >= 2400
    assert s["footOnlyComparison"]["matchedDirectionAgreement"] == 1.0
    assert s["footOnlyComparison"]["footOnlyF1"] >= 0.85

    # No duplicate/overlapping turns for the same dancer in any clip
    for cid, c in data["clips"].items():
        if c.get("skipped"):
            continue
        by_d = {"Leader": [], "Follower": []}
        for t in c["turns"]:
            by_d[t["dancer"]].append(t)
        for role, ts in by_d.items():
            ts.sort(key=lambda x: x["startSec"])
            for a, b in zip(ts, ts[1:]):
                assert b["startSec"] >= a["endSec"] - 1e-6, (cid, role, a, b)


def test_clip_tags_json_contains_all_turn_element_subclasses():
    tags_data = json.load(open(os.path.join(REPO, "web", "public", "mocap", "clip_tags.json"), encoding="utf-8"))
    el_tags = {t["tag"]: t["count"] for t in tags_data["taxonomy"]["Element"]}
    expected = [
        "Turn", "Turn Left", "Turn Right",
        "Half Turn", "Full Turn", "1.5 Turns", "Multiple Turns",
        "Turn on 1", "Turn on 3", "Turn on 5", "Turn on 7",
    ]
    for name in expected:
        assert name in el_tags, name
        assert el_tags[name] > 0, name
