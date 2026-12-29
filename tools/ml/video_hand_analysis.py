"""2D multi-person pose handhold and hand-plane level analysis for raw training video clips.

Uses OpenCV + Ultralytics YOLOv8-Pose (multi-person COCO 17-keypoint detector, MPS/CPU)
to extract couple wrist positions and anatomical landmarks, mapping them to:
  - The exact 7 HandHoldChoice options ("LeftRight", "RightLeft", "RightRight", "LeftLeft",
    "BothHands", "CrossHandsRightUp", "CrossHandsLeftUp") with change-only tracking.
  - The exact 7 salsa.dsl.HandPlane levels ("Hip", "SolarPlexus", "Chest",
    "ShoulderBlade", "NeckShoulder", "Halo", "TopShelf").
"""

from __future__ import annotations

import argparse
import json
import math
from collections import Counter
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple

from .hand_analysis import HANDHOLD_CHOICES, HAND_LEVELS_ASC, mark_handhold_changes
from .mirror_filter import select_clip, yolo_result_detections

# Normalized 2D wrist-to-wrist contact threshold as a fraction of mean torso height (neck-to-root).
DEFAULT_2D_CONTACT_RATIO: float = 0.65

# COCO-17 keypoint indices used for handhold & hand-level extraction
COCO_IDX = {
    "nose": 0,
    "leftShoulder": 5,
    "rightShoulder": 6,
    "leftElbow": 7,
    "rightElbow": 8,
    "leftWrist": 9,
    "rightWrist": 10,
    "leftHip": 11,
    "rightHip": 12,
}


def _dist2d(a: Sequence[float], b: Sequence[float]) -> float:
    return math.hypot(a[0] - b[0], a[1] - b[1])


def classify_2d_handhold(
    dancer_a_joints: Dict[str, Sequence[float]],
    dancer_b_joints: Dict[str, Sequence[float]],
    torso_scale: float,
    contact_ratio: float = DEFAULT_2D_CONTACT_RATIO,
) -> Optional[str]:
    """Classify one of the 7 HandHoldChoice values from two dancers' 2D wrist joints (y-up)."""
    if torso_scale <= 1e-4:
        return None
    thresh = torso_scale * contact_ratio

    al = dancer_a_joints.get("leftWrist")
    ar = dancer_a_joints.get("rightWrist")
    bl = dancer_b_joints.get("leftWrist")
    br = dancer_b_joints.get("rightWrist")

    d_lr = _dist2d(al, br) if (al is not None and br is not None) else math.inf
    d_rl = _dist2d(ar, bl) if (ar is not None and bl is not None) else math.inf
    d_rr = _dist2d(ar, br) if (ar is not None and br is not None) else math.inf
    d_ll = _dist2d(al, bl) if (al is not None and bl is not None) else math.inf

    lr_ok = d_lr <= thresh
    rl_ok = d_rl <= thresh
    rr_ok = d_rr <= thresh
    ll_ok = d_ll <= thresh

    open_double = lr_ok and rl_ok
    cross_double = rr_ok and ll_ok

    if open_double and cross_double:
        if (d_lr + d_rl) <= (d_rr + d_ll):
            return "BothHands"
        y_rr = 0.5 * (ar[1] + br[1])
        y_ll = 0.5 * (al[1] + bl[1])
        return "CrossHandsRightUp" if y_rr >= y_ll else "CrossHandsLeftUp"

    if open_double:
        return "BothHands"
    if cross_double:
        y_rr = 0.5 * (ar[1] + br[1])
        y_ll = 0.5 * (al[1] + bl[1])
        return "CrossHandsRightUp" if y_rr >= y_ll else "CrossHandsLeftUp"

    candidates = [
        (d_lr, "LeftRight"),
        (d_rl, "RightLeft"),
        (d_rr, "RightRight"),
        (d_ll, "LeftLeft"),
    ]
    best_d, best_name = min(candidates, key=lambda item: item[0])
    return best_name if best_d <= thresh else None


def classify_2d_hand_level(
    hand_y: float,
    root_y: float,
    shoulder_y: float,
    nose_y: Optional[float] = None,
) -> str:
    """Map a 2D normalized hand height (y-up) to the nearest of the 7 salsa.dsl.HandPlane levels."""
    torso = max(0.05, shoulder_y - root_y)
    hip_y = root_y
    chest_y = root_y + 0.68 * torso
    solar_y = 0.5 * (hip_y + chest_y)
    shoulder_blade_y = chest_y + 0.65 * (shoulder_y - chest_y)
    neck_shoulder_y = shoulder_y
    head_top_y = (nose_y + 0.18 * torso) if nose_y is not None else (shoulder_y + 0.42 * torso)
    halo_y = head_top_y + 0.10 * torso
    top_shelf_y = shoulder_y + 1.05 * torso

    anchors = (
        ("Hip", hip_y),
        ("SolarPlexus", solar_y),
        ("Chest", chest_y),
        ("ShoulderBlade", shoulder_blade_y),
        ("NeckShoulder", neck_shoulder_y),
        ("Halo", halo_y),
        ("TopShelf", top_shelf_y),
    )
    return min(anchors, key=lambda item: abs(hand_y - item[1]))[0]


def summarize_clip_frames(frames: Sequence[dict]) -> dict:
    """Compute per-frame handhold (with change-only flag) and handLevel summary for a clip."""
    raw_holds: List[Optional[str]] = []
    raw_levels: List[Optional[str]] = []
    times: List[float] = []

    for fr in frames:
        t = float(fr["t"])
        people = fr.get("people", [])
        hold: Optional[str] = None
        level: Optional[str] = None

        if len(people) >= 2:
            pa, pb = people[0], people[1]
            torso = 0.5 * (float(pa["torsoHeight"]) + float(pb["torsoHeight"]))
            hold = classify_2d_handhold(pa["joints"], pb["joints"], torso)
            wrist_ys = []
            for p in (pa, pb):
                for wn in ("leftWrist", "rightWrist"):
                    if wn in p["joints"]:
                        wrist_ys.append(float(p["joints"][wn][1]))
            if wrist_ys:
                root_y = 0.5 * (float(pa["joints"]["root"][1]) + float(pb["joints"]["root"][1]))
                sh_ys = [
                    float(p["joints"][sn][1])
                    for p in (pa, pb)
                    for sn in ("leftShoulder", "rightShoulder")
                    if sn in p["joints"]
                ]
                sh_y = sum(sh_ys) / len(sh_ys) if sh_ys else 0.5 * (
                    float(pa["joints"]["neck"][1]) + float(pb["joints"]["neck"][1])
                )
                nose_ys = [float(p["joints"]["nose"][1]) for p in (pa, pb) if "nose" in p["joints"]]
                nose_y = sum(nose_ys) / len(nose_ys) if nose_ys else None
                level = classify_2d_hand_level(max(wrist_ys), root_y, sh_y, nose_y)
        elif len(people) == 1:
            p = people[0]
            wrist_ys = [float(p["joints"][wn][1]) for wn in ("leftWrist", "rightWrist") if wn in p["joints"]]
            if wrist_ys:
                root_y = float(p["joints"]["root"][1])
                sh_ys = [float(p["joints"][sn][1]) for sn in ("leftShoulder", "rightShoulder") if sn in p["joints"]]
                sh_y = sum(sh_ys) / len(sh_ys) if sh_ys else float(p["joints"]["neck"][1])
                nose_y = float(p["joints"]["nose"][1]) if "nose" in p["joints"] else None
                level = classify_2d_hand_level(max(wrist_ys), root_y, sh_y, nose_y)

        times.append(t)
        raw_holds.append(hold)
        raw_levels.append(level)

    changed_mask = mark_handhold_changes(raw_holds)
    transitions = [
        {"t_sec": times[i], "handHold": raw_holds[i]}
        for i in range(len(times))
        if changed_mask[i] and raw_holds[i] is not None
    ]
    level_counts = Counter(l for l in raw_levels if l is not None)
    dominant_level = level_counts.most_common(1)[0][0] if level_counts else None
    peak_level = (
        max(level_counts.keys(), key=lambda lvl: HAND_LEVELS_ASC.index(lvl))
        if level_counts
        else None
    )

    return {
        "framesAnalyzed": len(times),
        "handHoldTransitions": transitions,
        "dominantHandLevel": dominant_level,
        "peakHandLevel": peak_level,
        "handLevelCounts": dict(level_counts),
        "samples": [
            {
                "t_sec": times[i],
                "handHold": raw_holds[i] or "None",
                "handHoldChanged": changed_mask[i],
                "handLevel": raw_levels[i] or "None",
            }
            for i in range(len(times))
        ],
    }


def _people_from_result(res) -> Tuple[List[dict], List[dict]]:
    """All usable people of one YOLO result, each with its normalised bbox (image coords, y down)."""
    h, w = res.orig_shape
    boxes = res.boxes.xyxy.cpu().numpy() if res.boxes is not None else []
    people: List[dict] = []
    if res.keypoints is not None and res.keypoints.xy is not None:
        xy_all = res.keypoints.xy.cpu().numpy()
        cf_all = res.keypoints.conf.cpu().numpy() if res.keypoints.conf is not None else None
        for p_i in range(len(xy_all)):
            xy = xy_all[p_i]
            cf = cf_all[p_i] if cf_all is not None else None
            joints: Dict[str, List[float]] = {}
            for name, idx in COCO_IDX.items():
                c = float(cf[idx]) if cf is not None else 1.0
                x_px, y_px = float(xy[idx][0]), float(xy[idx][1])
                if c >= 0.2 and (x_px > 0 or y_px > 0):
                    # Convert to normalized y-up coordinates [0..1]
                    joints[name] = [x_px / max(1, w), 1.0 - (y_px / max(1, h)), c]
            if "leftShoulder" in joints and "rightShoulder" in joints:
                joints["neck"] = [
                    0.5 * (joints["leftShoulder"][0] + joints["rightShoulder"][0]),
                    0.5 * (joints["leftShoulder"][1] + joints["rightShoulder"][1]),
                    min(joints["leftShoulder"][2], joints["rightShoulder"][2]),
                ]
            if "leftHip" in joints and "rightHip" in joints:
                joints["root"] = [
                    0.5 * (joints["leftHip"][0] + joints["rightHip"][0]),
                    0.5 * (joints["leftHip"][1] + joints["rightHip"][1]),
                    min(joints["leftHip"][2], joints["rightHip"][2]),
                ]
            if "neck" not in joints or "root" not in joints:
                continue
            torso = _dist2d(joints["neck"], joints["root"])
            if torso < 0.05:
                continue
            person = {
                "joints": joints,
                "centerX": 0.5 * (joints["neck"][0] + joints["root"][0]),
                "torsoHeight": torso,
            }
            if p_i < len(boxes):
                b = boxes[p_i]
                person["bbox"] = {
                    "x1": float(b[0]) / max(1, w),
                    "y1": float(b[1]) / max(1, h),
                    "x2": float(b[2]) / max(1, w),
                    "y2": float(b[3]) / max(1, h),
                }
            people.append(person)
    return people, yolo_result_detections(res)


def _legacy_top2(people: Sequence[dict]) -> List[dict]:
    """Previous behaviour: the two people with the largest torso, ordered left to right."""
    return sorted(sorted(people, key=lambda p: p["torsoHeight"], reverse=True)[:2], key=lambda p: p["centerX"])


def select_clip_people(
    frames_people: Sequence[List[dict]], frames_dets: Sequence[List[dict]], mirror: str = "auto"
) -> Tuple[List[List[dict]], dict, Optional[list]]:
    """Choose the analysed couple per frame; in mirror scenes reject reflections automatically.

    Non-mirror clips keep the previous rule (two largest torsos). In a mirror scene only people whose
    detection was selected by the mirror filter are kept, so a missing partner is never replaced by a reflection.
    Returns (selected people per frame, info dict, per-frame FrameSelection or None).
    """
    selections, info = select_clip(frames_dets, mode=mirror)
    if not info.get("mirrorScene"):
        return [_legacy_top2(people) for people in frames_people], info, None
    out: List[List[dict]] = []
    for people, dets, sel in zip(frames_people, frames_dets, selections):
        keep = [dets[i] for i in sel.selected]
        chosen = [
            p
            for p in people
            if "bbox" in p
            and any(
                abs(d["x1"] - p["bbox"]["x1"]) < 1e-6 and abs(d["y2"] - p["bbox"]["y2"]) < 1e-6 for d in keep
            )
        ]
        out.append(sorted(chosen, key=lambda p: p["centerX"]))
    return out, info, selections


def _extract_clip_frames_yolo(
    video_path: Path, model, fps: float = 1.0, mirror: str = "auto", info_out: Optional[dict] = None
) -> List[dict]:
    import cv2

    cap = cv2.VideoCapture(str(video_path))
    if not cap.isOpened():
        return []
    src_fps = cap.get(cv2.CAP_PROP_FPS) or 25.0
    total_frames = int(cap.get(cv2.CAP_PROP_FRAME_COUNT) or 0)
    step = max(1, int(round(src_fps / max(0.25, fps))))

    sampled_imgs = []
    sampled_times = []
    frame_idx = 0
    while frame_idx < total_frames:
        cap.set(cv2.CAP_PROP_POS_FRAMES, frame_idx)
        ok, img = cap.read()
        if not ok or img is None:
            break
        sampled_imgs.append(img)
        sampled_times.append(round(frame_idx / src_fps, 2))
        frame_idx += step
    cap.release()

    if not sampled_imgs:
        return []

    results = model.predict(sampled_imgs, verbose=False, imgsz=640, conf=0.25)
    frames_people: List[List[dict]] = []
    frames_dets: List[List[dict]] = []
    for res in results:
        people, dets = _people_from_result(res)
        frames_people.append(people)
        frames_dets.append(dets)

    selected, info, selections = select_clip_people(frames_people, frames_dets, mirror=mirror)
    if info_out is not None:
        info_out.update(info)
        if selections is not None:
            info_out["mirrorRejected"] = sum(len(x.rejected) for x in selections)
            info_out["selectedMirrorLeaks"] = sum(
                1
                for sel, dets in zip(selections, frames_dets)
                for i in sel.selected
                if 0.5 * (dets[i]["x1"] + dets[i]["x2"]) >= float(info["split"])
            )
            info_out["framesWithTwoSelected"] = sum(1 for x in selections if len(x.selected) == 2)
            info_out["framesSampled"] = len(selections)
    frames_out: List[dict] = []
    for t, people in zip(sampled_times, selected):
        clean = [{k: v for k, v in p.items() if k != "bbox"} for p in people]
        frames_out.append({"t": t, "people": clean})
    return frames_out


def analyze_manifest(manifest_path: Path, author: str, model, fps: float = 1.0, mirror: str = "auto") -> dict:
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    clips_dir = Path(manifest["clips_dir"])
    segments = manifest.get("segments", [])

    analyzed_segments = []
    clip_infos: List[dict] = []
    for seg in segments:
        fpath = clips_dir / seg["filename"]
        info: dict = {}
        frames = _extract_clip_frames_yolo(fpath, model, fps=fps, mirror=mirror, info_out=info) if fpath.exists() else []
        summary = summarize_clip_frames(frames)
        clip_infos.append(info)
        analyzed_segments.append(
            {
                "index": seg["index"],
                "filename": seg["filename"],
                "slug": seg.get("slug", ""),
                "on_screen_label": seg.get("on_screen_label", ""),
                "category": seg.get("category", ""),
                "start_sec": seg["start_sec"],
                "end_sec": seg["end_sec"],
                "duration_sec": seg["duration_sec"],
                "handHoldTransitions": summary["handHoldTransitions"],
                "dominantHandLevel": summary["dominantHandLevel"],
                "peakHandLevel": summary["peakHandLevel"],
                "handLevelCounts": summary["handLevelCounts"],
                "framesAnalyzed": summary["framesAnalyzed"],
            }
        )

    return {
        "video_id": manifest["video_id"],
        "title": manifest["title"],
        "author": author,
        "channel": manifest.get("channel", author),
        "source_url": manifest.get("source_url", ""),
        "clips_dir": str(clips_dir),
        "segmentCount": len(analyzed_segments),
        "personSelection": _person_selection_summary(mirror, clip_infos),
        "segments": analyzed_segments,
    }


def _person_selection_summary(mirror: str, clip_infos: Sequence[dict]) -> dict:
    'Summarise which clips were treated as mirror scenes and how the couple was selected.'
    mirror_clips = [c for c in clip_infos if c.get("mirrorScene")]
    out = {
        "mode": mirror,
        "method": "tools.ml.mirror_filter (automatic mirror-scene detection, foreground couple selection)",
        "mirrorSceneClips": len(mirror_clips),
        "clipsChecked": len(clip_infos),
    }
    if mirror_clips:
        out["mirrorRejectedDetections"] = sum(int(c.get("mirrorRejected", 0)) for c in mirror_clips)
        out["selectedInMirrorZone"] = sum(int(c.get("selectedMirrorLeaks", 0)) for c in mirror_clips)
        out["framesSampled"] = sum(int(c.get("framesSampled", 0)) for c in mirror_clips)
        out["framesWithTwoSelected"] = sum(int(c.get("framesWithTwoSelected", 0)) for c in mirror_clips)
        splits = [float(c["split"]) for c in mirror_clips if "split" in c]
        if splits:
            out["mirrorSplitX"] = round(sum(splits) / len(splits), 3)
    return out


def main() -> None:
    import torch
    from ultralytics import YOLO

    parser = argparse.ArgumentParser(description="Run 2D pose hand analysis on cut training videos.")
    parser.add_argument("--fps", type=float, default=1.0)
    parser.add_argument("--model", type=str, default="yolov8n-pose.pt")
    parser.add_argument(
        "--out",
        type=Path,
        default=Path("web/public/mocap/training_videos_hand_analysis.json"),
    )
    parser.add_argument(
        "--mirror",
        choices=["auto", "mirror", "off"],
        default="auto",
        help="couple selection: auto = detect mirror walls automatically, mirror = force, off = legacy two largest",
    )
    parser.add_argument(
        "--only",
        action="append",
        default=None,
        help="only (re)analyse this video id; other videos are kept unchanged from --out if it exists",
    )
    args = parser.parse_args()

    device = "mps" if torch.backends.mps.is_available() else "cpu"
    model = YOLO(args.model)
    model.to(device)

    sources = [
        (Path("/Volumes/ORICO/rgb-mocap-prototype/clips/K9jNJCZ420E/manifest.json"), "Yant y Polina (Poly Na)"),
        (Path("/Volumes/ORICO/rgb-mocap-prototype/clips/ekuRErhF_l4/manifest.json"), "jose lunares 2"),
    ]
    previous: Dict[str, dict] = {}
    if args.only and args.out.exists():
        for v in json.loads(args.out.read_text(encoding="utf-8")).get("videos", []):
            previous[v["video_id"]] = v
    videos = []
    for mp, author in sources:
        if not mp.exists():
            continue
        vid = mp.parent.name
        if args.only and vid not in args.only and vid in previous:
            videos.append(previous[vid])
            continue
        videos.append(analyze_manifest(mp, author, model=model, fps=args.fps, mirror=args.mirror))
    payload = {
        "version": 1,
        "handHoldChoices": list(HANDHOLD_CHOICES),
        "handLevels": list(HAND_LEVELS_ASC),
        "videos": videos,
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(payload, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    for v in videos:
        total_trans = sum(len(s["handHoldTransitions"]) for s in v["segments"])
        with_levels = sum(1 for s in v["segments"] if s["dominantHandLevel"])
        print(
            f"{v['video_id']} ({v['author']}): {v['segmentCount']} clips analyzed, "
            f"{total_trans} handhold transitions, {with_levels}/{v['segmentCount']} clips with hand levels"
        )
        if "personSelection" in v:
            print(f"    personSelection: {v['personSelection']}")


if __name__ == "__main__":
    main()

