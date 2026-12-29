"""Unit tests for the automatic mirror-reflection filter (tools/ml/mirror_filter.py)."""

from __future__ import annotations

from tools.ml.mirror_filter import (
    MirrorCoupleSelector,
    box_center_x,
    dedupe_detections,
    detect_mirror_scene,
    learn_mirror_split,
    select_clip,
)
from tools.ml.video_hand_analysis import select_clip_people


def box(cx: float, height: float, bottom: float, width: float = 0.08) -> dict:
    return {"x1": cx - width / 2, "x2": cx + width / 2, "y1": bottom - height, "y2": bottom, "conf": 0.9}


# Geometry measured on ekuRErhF_l4 (1920x1080): real couple left, larger, feet lower; reflections right.
REAL_A = box(0.26, 0.62, 0.86)
REAL_B = box(0.38, 0.58, 0.82)
MIRROR_A = box(0.71, 0.42, 0.69)
MIRROR_B = box(0.75, 0.40, 0.66)


def mirror_frame() -> list:
    return [REAL_A, MIRROR_B, REAL_B, MIRROR_A]


def plain_frame(shift: float = 0.0) -> list:
    return [box(0.40 + shift, 0.72, 0.90), box(0.55 + shift, 0.70, 0.89)]


def test_detects_mirror_scene_from_geometry() -> None:
    is_mirror, diag = detect_mirror_scene([mirror_frame()] * 6)
    assert is_mirror
    assert diag["rightToLeftHeightRatio"] < 0.85
    assert diag["bottomGap"] > 0.05


def test_plain_video_is_not_a_mirror_scene() -> None:
    is_mirror, _ = detect_mirror_scene([plain_frame(), plain_frame(0.03), plain_frame(-0.02)])
    assert not is_mirror


def test_plain_video_with_occasional_small_background_person_is_not_mirror() -> None:
    frames = [plain_frame()] * 8
    frames[2] = plain_frame() + [box(0.80, 0.10, 0.50, width=0.03)]
    is_mirror, _ = detect_mirror_scene(frames)
    assert not is_mirror


def test_mirror_filter_selects_real_couple_and_rejects_reflections() -> None:
    sels, info = select_clip([mirror_frame()] * 4, mode="auto")
    assert info["mirrorScene"] is True
    for sel in sels:
        assert sorted(sel.selected) == [0, 2]
        assert sorted(sel.rejected) == [1, 3]


def test_missing_partner_is_not_replaced_by_a_reflection() -> None:
    frame = [REAL_A, MIRROR_A, MIRROR_B]  # partner occluded / not detected
    sels, info = select_clip([mirror_frame(), frame, mirror_frame()], mode="auto")
    assert info["mirrorScene"] is True
    assert sels[1].selected == [0]
    assert sorted(sels[1].rejected) == [1, 2]


def test_legacy_selection_for_non_mirror_clip_keeps_two_largest() -> None:
    small = box(0.9, 0.2, 0.5, width=0.03)
    frames = [plain_frame() + [small]] * 3
    sels, info = select_clip(frames, mode="auto")
    assert info["mirrorScene"] is False
    for sel in sels:
        assert sel.selected == [0, 1]
        assert sel.rejected == []


def test_forced_modes() -> None:
    sels_off, info_off = select_clip([mirror_frame()], mode="off")
    assert info_off["mirrorScene"] is False
    # legacy picks the two largest boxes = the real couple here, but a reflection can win when a real dancer is missed
    sels_forced, info_forced = select_clip([[REAL_A, MIRROR_A, MIRROR_B]], mode="mirror")
    assert info_forced["mirrorScene"] is True
    assert sels_forced[0].selected == [0]


def test_learned_split_lies_between_groups() -> None:
    split = learn_mirror_split([mirror_frame()] * 3)
    assert 0.52 <= split <= 0.62
    assert box_center_x(REAL_B) < split < box_center_x(MIRROR_A)


def test_extra_foreground_detection_is_not_selected_couple_wins_by_proximity() -> None:
    extra = box(0.08, 0.30, 0.55, width=0.05)
    sel = MirrorCoupleSelector(mirror_scene=True)
    res = sel.select([REAL_A, REAL_B, extra, MIRROR_A])
    assert res.selected == [0, 1]
    assert res.others == [2] and res.rejected == [3]


def test_partially_hidden_partner_on_foreground_side_is_kept() -> None:
    # short box of the partner partly hidden behind the other dancer (observed in ekuRErhF_l4)
    partial = box(0.37, 0.40, 0.66, width=0.07)
    sel = MirrorCoupleSelector(mirror_scene=True)
    res = sel.select([box(0.30, 0.72, 0.86), partial, MIRROR_A, MIRROR_B])
    assert res.selected == [0, 1]


def test_learned_split_never_moves_left_of_default() -> None:
    frames = [[box(0.25, 0.62, 0.86), box(0.33, 0.58, 0.82), MIRROR_A, MIRROR_B]] * 3
    assert learn_mirror_split(frames) >= 0.58


def test_pair_choice_prefers_spatially_close_dancers_and_continuity() -> None:
    far = box(0.05, 0.57, 0.80, width=0.06)  # foreground-sized but far from the couple
    sel = MirrorCoupleSelector(mirror_scene=True)
    first = sel.select([REAL_A, REAL_B, MIRROR_A])
    assert first.selected == [0, 1]
    second = sel.select([far, REAL_A, REAL_B, MIRROR_A])
    assert second.selected == [1, 2]


def test_dedupe_drops_duplicate_boxes() -> None:
    dup = dict(REAL_A, x1=REAL_A["x1"] + 0.002)
    assert dedupe_detections([REAL_A, dup, REAL_B]) == [0, 2]


def _person(b: dict, torso: float) -> dict:
    return {"joints": {}, "centerX": box_center_x(b), "torsoHeight": torso, "bbox": dict(b)}


def test_video_hand_analysis_uses_filter_only_in_mirror_scenes() -> None:
    # mirror clip where one reflection has a larger torso than the partly occluded partner
    people = [_person(REAL_A, 0.25), _person(MIRROR_A, 0.20), _person(REAL_B, 0.15), _person(MIRROR_B, 0.19)]
    frames_people = [people] * 3
    frames_dets = [[REAL_A, MIRROR_A, REAL_B, MIRROR_B]] * 3
    out, info, sels = select_clip_people(frames_people, frames_dets, mirror="auto")
    assert info["mirrorScene"] is True
    for chosen in out:
        assert [p["centerX"] for p in chosen] == [box_center_x(REAL_A), box_center_x(REAL_B)]
    assert all("bbox" in p for p in people)  # input not mutated

    # non-mirror clip: legacy top-2 by torso
    plain = [box(0.40, 0.72, 0.90), box(0.55, 0.70, 0.89), box(0.50, 0.30, 0.60)]
    ppl = [_person(plain[0], 0.30), _person(plain[1], 0.10), _person(plain[2], 0.20)]
    out2, info2, sels2 = select_clip_people([ppl] * 2, [plain] * 2, mirror="auto")
    assert info2["mirrorScene"] is False and sels2 is None
    assert [p["torsoHeight"] for p in out2[0]] == [0.30, 0.20]
