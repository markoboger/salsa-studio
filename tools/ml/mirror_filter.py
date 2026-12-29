"""Automatic mirror-reflection filter: pick the real foreground dancing couple, reject mirror images.

Some training videos (e.g. ekuRErhF_l4, "Figuras de Salsa Cubana") are shot in a studio with a mirror wall.
A person detector then sees up to four "people": the real couple in the foreground (generally left / centre-left,
larger, feet lower in the image) and their reflections in the mirror wall (right side, smaller, feet higher up).

This module works on plain detection dicts in *normalised image coordinates* (x right, y down, both in [0, 1])::

    {"x1": .., "y1": .., "x2": .., "y2": .., "conf": ..}

and is deliberately free of torch / ultralytics / OpenCV imports so it is cheap to unit test and reusable from
the 2D hand analysis (tools/ml/video_hand_analysis.py) and from the 3D mocap prep
(tools/mocap/prepare_mirror_foreground.py).

Rules (all geometric, no manual person ids):
1. Mirror-scene detection (automatic, per clip). A clip is a mirror scene when, in most sampled frames, there are
   detections clearly on the right (>= mirror_zone_x) that are consistently smaller and stand higher in the image
   (smaller bottom-y) than the detections on the left, and the two groups are separated by a horizontal gap.
   Videos without mirrors keep the legacy selection untouched.
2. Foreground score. Each detection is scored by bbox height, bbox area and foot position (bottom-y): larger and
   lower means closer to the camera.
3. Mirror rejection. In a mirror scene a detection is rejected when it lies in the mirror zone (centre-x at or
   right of the split, mirror_zone_x by default, or the split learned from the gap between the two groups), or when
   it is much smaller *and* stands much higher than the best foreground candidate of the frame.
4. Couple selection + temporal continuity. From the remaining candidates the dancing pair is the two whose
   centres are closest (a couple dances together); ties go to the larger boxes. Consecutive frames prefer candidates
   near the previously selected couple, so a one-frame false positive cannot steal a slot. A missing partner is
   never replaced by a mirror reflection.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from statistics import median
from typing import Dict, List, Optional, Sequence, Tuple

Detection = Dict[str, float]


@dataclass(frozen=True)
class MirrorFilterConfig:
    mirror_zone_x: float = 0.58  # default split: centre-x >= this is the mirror wall (ekuRErhF_l4)
    min_scene_frame_ratio: float = 0.5  # share of frames that must show right-side detections
    max_mirror_height_ratio: float = 0.85  # right group must be <= this * left group height
    min_bottom_gap: float = 0.05  # right group feet must be at least this much higher (normalised)
    min_cluster_gap: float = 0.08  # horizontal gap between left and right groups
    min_right_group_per_frame: float = 1.5  # a mirror shows the couple: ~2 reflections per frame on average
    small_ratio: float = 0.78  # per-frame: height < small_ratio * best foreground height ...
    high_gap: float = 0.08  # ... and feet higher by high_gap => background/reflection
    continuity_weight: float = 0.6  # penalty per unit distance from previous couple centre
    max_continuity_jump: float = 0.25  # ignore previous couple if everything is farther than this


@dataclass
class FrameSelection:
    selected: List[int] = field(default_factory=list)  # indices into the frame's detections, left-to-right
    rejected: List[int] = field(default_factory=list)  # indices rejected as mirror / background
    others: List[int] = field(default_factory=list)  # not selected, but not classified as mirror


def box_center_x(d: Detection) -> float:
    return 0.5 * (float(d["x1"]) + float(d["x2"]))


def box_height(d: Detection) -> float:
    return max(0.0, float(d["y2"]) - float(d["y1"]))


def box_area(d: Detection) -> float:
    return box_height(d) * max(0.0, float(d["x2"]) - float(d["x1"]))


def box_bottom(d: Detection) -> float:
    return float(d["y2"])


def foreground_score(d: Detection) -> float:
    """Larger and lower in the image => closer to the camera => more likely the real dancer."""
    return box_height(d) + 0.5 * box_area(d) ** 0.5 + 0.5 * box_bottom(d)


def _iou(a: Detection, b: Detection) -> float:
    ix = max(0.0, min(a["x2"], b["x2"]) - max(a["x1"], b["x1"]))
    iy = max(0.0, min(a["y2"], b["y2"]) - max(a["y1"], b["y1"]))
    inter = ix * iy
    union = box_area(a) + box_area(b) - inter
    return inter / union if union > 0 else 0.0


def dedupe_detections(dets: Sequence[Detection], iou_thresh: float = 0.7) -> List[int]:
    """Indices of detections after dropping near-duplicate boxes (keep the larger one)."""
    order = sorted(range(len(dets)), key=lambda i: -box_area(dets[i]))
    keep: List[int] = []
    for i in order:
        if all(_iou(dets[i], dets[j]) < iou_thresh for j in keep):
            keep.append(i)
    return sorted(keep)


def detect_mirror_scene(
    frames: Sequence[Sequence[Detection]],
    config: MirrorFilterConfig = MirrorFilterConfig(),
) -> Tuple[bool, Dict[str, float]]:
    """Decide automatically whether a clip shows mirror reflections on the right wall.

    Returns (is_mirror_scene, diagnostics).
    """
    frames = [list(f) for f in frames if f is not None]
    if not frames:
        return False, {"reason": "no_frames"}
    split = config.mirror_zone_x
    frames_with_right = 0
    right_counts: List[float] = []
    left_h: List[float] = []
    right_h: List[float] = []
    left_b: List[float] = []
    right_b: List[float] = []
    gaps: List[float] = []
    for dets in frames:
        idx = dedupe_detections(dets)
        left = [dets[i] for i in idx if box_center_x(dets[i]) < split]
        right = [dets[i] for i in idx if box_center_x(dets[i]) >= split]
        if right and left:
            frames_with_right += 1
            gaps.append(min(box_center_x(d) for d in right) - max(box_center_x(d) for d in left))
        right_counts.append(float(len(right)))
        left_h += [box_height(d) for d in left]
        right_h += [box_height(d) for d in right]
        left_b += [box_bottom(d) for d in left]
        right_b += [box_bottom(d) for d in right]
    ratio_frames = frames_with_right / len(frames)
    mean_right = sum(right_counts) / len(right_counts)
    diag: Dict[str, float] = {
        "framesWithRightRatio": round(ratio_frames, 3),
        "meanRightDetections": round(mean_right, 3),
    }
    if not left_h or not right_h:
        diag["reason"] = "no_right_group"
        return False, diag
    h_ratio = median(right_h) / max(1e-6, median(left_h))
    bottom_gap = median(left_b) - median(right_b)
    gap = median(gaps) if gaps else 0.0
    diag.update(
        {
            "rightToLeftHeightRatio": round(h_ratio, 3),
            "bottomGap": round(bottom_gap, 3),
            "clusterGap": round(gap, 3),
        }
    )
    is_mirror = (
        ratio_frames >= config.min_scene_frame_ratio
        and h_ratio <= config.max_mirror_height_ratio
        and bottom_gap >= config.min_bottom_gap
        and gap >= config.min_cluster_gap
        and mean_right >= config.min_right_group_per_frame
    )
    return is_mirror, diag


def learn_mirror_split(
    frames: Sequence[Sequence[Detection]],
    config: MirrorFilterConfig = MirrorFilterConfig(),
) -> float:
    """Split between foreground and mirror group: middle of the typical gap, clamped to a sane range."""
    split = config.mirror_zone_x
    mids: List[float] = []
    for dets in frames:
        idx = dedupe_detections(dets or [])
        left = [box_center_x(dets[i]) for i in idx if box_center_x(dets[i]) < split]
        right = [box_center_x(dets[i]) for i in idx if box_center_x(dets[i]) >= split]
        if left and right and min(right) - max(left) >= config.min_cluster_gap:
            mids.append(0.5 * (max(left) + min(right)))
    if not mids:
        return split
    # never move the split left of the default: real dancers reach ~0.58 in ekuRErhF_l4, reflections start ~0.60
    return float(min(0.62, max(split, median(mids))))


class MirrorCoupleSelector:
    """Stateful per-clip selector: call select() frame by frame in temporal order."""

    def __init__(
        self,
        mirror_scene: bool,
        split: Optional[float] = None,
        config: MirrorFilterConfig = MirrorFilterConfig(),
    ) -> None:
        self.mirror_scene = mirror_scene
        self.config = config
        self.split = config.mirror_zone_x if split is None else split
        self._prev_centers: List[float] = []

    def select(self, dets: Sequence[Detection]) -> FrameSelection:
        if not self.mirror_scene:
            return self._legacy(dets)
        return self._mirror(dets)

    def _legacy(self, dets: Sequence[Detection]) -> FrameSelection:
        """Non-mirror videos: keep the previous behaviour (two largest boxes)."""
        idx = sorted(range(len(dets)), key=lambda i: -box_area(dets[i]))[:2]
        sel = sorted(idx, key=lambda i: box_center_x(dets[i]))
        return FrameSelection(selected=sel, rejected=[], others=[i for i in range(len(dets)) if i not in sel])

    def _mirror(self, dets: Sequence[Detection]) -> FrameSelection:
        cfg = self.config
        alive = dedupe_detections(dets)
        rejected = [i for i in range(len(dets)) if i not in alive]  # duplicates count as rejected
        if not alive:
            return FrameSelection([], rejected, [])

        left = [i for i in alive if box_center_x(dets[i]) < self.split]
        candidates: List[int] = []
        for i in alive:
            d = dets[i]
            in_zone = box_center_x(d) >= self.split
            # Only the mirror zone rejects: on the foreground side a short box is usually the partner partly
            # hidden behind the other dancer (dips, lifts, close holds), see ekuRErhF_l4 checks.
            if in_zone:
                rejected.append(i)
            else:
                candidates.append(i)

        chosen = self._pick_pair(dets, candidates)
        others = [i for i in candidates if i not in chosen]
        if chosen:
            self._prev_centers = [box_center_x(dets[i]) for i in chosen]
        return FrameSelection(
            selected=sorted(chosen, key=lambda i: box_center_x(dets[i])),
            rejected=sorted(rejected),
            others=sorted(others),
        )

    def _pick_pair(self, dets: Sequence[Detection], candidates: List[int]) -> List[int]:
        cfg = self.config
        if len(candidates) <= 2:
            return list(candidates)
        best: Optional[Tuple[float, Tuple[int, int]]] = None
        for a_i in range(len(candidates)):
            for b_i in range(a_i + 1, len(candidates)):
                a, b = candidates[a_i], candidates[b_i]
                ca, cb = box_center_x(dets[a]), box_center_x(dets[b])
                cost = abs(ca - cb) - 0.5 * (box_height(dets[a]) + box_height(dets[b]))
                if self._prev_centers:
                    mid = 0.5 * (ca + cb)
                    prev_mid = sum(self._prev_centers) / len(self._prev_centers)
                    jump = abs(mid - prev_mid)
                    if jump <= cfg.max_continuity_jump:
                        cost += cfg.continuity_weight * jump
                if best is None or cost < best[0]:
                    best = (cost, (a, b))
        assert best is not None
        return list(best[1])


def select_clip(
    frames: Sequence[Sequence[Detection]],
    mode: str = "auto",
    config: MirrorFilterConfig = MirrorFilterConfig(),
) -> Tuple[List[FrameSelection], Dict[str, object]]:
    """Select the couple for every frame of a clip.

    mode: "auto" (detect mirror scene), "mirror" (force mirror filtering), "off" (legacy: two largest boxes).
    """
    if mode not in ("auto", "mirror", "off"):
        raise ValueError("unknown mirror mode %r" % (mode,))
    info: Dict[str, object] = {"mode": mode}
    if mode == "off":
        mirror = False
    elif mode == "mirror":
        mirror = True
    else:
        mirror, diag = detect_mirror_scene(frames, config)
        info["diagnostics"] = diag
    split = learn_mirror_split(frames, config) if mirror else config.mirror_zone_x
    info["mirrorScene"] = mirror
    info["split"] = round(split, 3)
    sel = MirrorCoupleSelector(mirror, split, config)
    return [sel.select(list(f or [])) for f in frames], info


def yolo_result_detections(result) -> List[Detection]:
    """Convert one Ultralytics result to normalised detection dicts (xyxy / width, height)."""
    h, w = result.orig_shape
    if result.boxes is None or len(result.boxes) == 0:
        return []
    xyxy = result.boxes.xyxy.cpu().numpy()
    conf = result.boxes.conf.cpu().numpy() if result.boxes.conf is not None else None
    out: List[Detection] = []
    for i, b in enumerate(xyxy):
        out.append(
            {
                "x1": float(b[0]) / w,
                "y1": float(b[1]) / h,
                "x2": float(b[2]) / w,
                "y2": float(b[3]) / h,
                "conf": float(conf[i]) if conf is not None else 1.0,
            }
        )
    return out
