"""Prepare a raw video for 3D mocap (FlowHMR / RGB MoCap, GVHMR, FreeMoCap) so mirror reflections are ignored.

Mirror-wall videos such as ekuRErhF_l4 show the real couple on the left and their reflections on the mirror wall
to the right. Trackers that simply take the N largest / most confident people (FlowHMR "--find-person --person 1
--person 2", pose_capture.py, split_dancers.py) can then pick a reflection whenever a real dancer is occluded.

This tool runs a person detector on every frame, uses tools.ml.mirror_filter to decide automatically whether the
clip is a mirror scene and which detections are the real foreground couple, and writes:
  * <out>.mp4          by default the whole mirror zone (x >= split, full height) filled with the median colour of
                       the foreground side, so no reflection (detected or missed) remains; optionally (--crop) the
                       video is additionally cropped to the foreground couple's region. Painting only the detected
                       reflection boxes (--mask-mode boxes|blur) is kept for comparison, but the filled rectangles
                       were themselves detected as "persons" by YOLO,
  * <out>.selection.json  per-frame selected / rejected boxes and the mirror-scene diagnostics.

Usage (from the repo root):
  python -m tools.mocap.prepare_mirror_foreground INPUT.mp4 OUT_PREFIX [--model yolov8n-pose.pt]
         [--mirror auto|mirror|off] [--mask-mode zone|boxes|blur] [--crop] [--detect-every 1]

Then run the 3D mocap on <out>.mp4 instead of INPUT.mp4. With --mirror auto a video without mirrors is copied
through unchanged (only re-encoded), so the tool is safe to put in front of any clip.
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path
from typing import Dict, List, Optional

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
from tools.ml.mirror_filter import select_clip, yolo_result_detections  # noqa: E402


def _detect_all(video: Path, model, conf: float, detect_every: int):
    import cv2

    cap = cv2.VideoCapture(str(video))
    if not cap.isOpened():
        raise SystemExit(f"cannot open {video}")
    fps = cap.get(cv2.CAP_PROP_FPS) or 30.0
    frames = []
    while True:
        ok, img = cap.read()  # sequential read: seeking per frame is very slow
        if not ok or img is None:
            break
        frames.append(img)
    cap.release()
    dets: List[List[dict]] = [[] for _ in frames]
    idx = list(range(0, len(frames), max(1, detect_every)))
    for start in range(0, len(idx), 32):
        chunk = idx[start : start + 32]
        results = model.predict([frames[i] for i in chunk], verbose=False, imgsz=640, conf=conf)
        for i, r in zip(chunk, results):
            dets[i] = yolo_result_detections(r)
    if detect_every > 1:
        # reuse the nearest earlier detection for skipped frames
        last: List[dict] = []
        for i in range(len(frames)):
            if i % detect_every == 0:
                last = dets[i]
            else:
                dets[i] = last
    return frames, dets, fps


def _paint(img: np.ndarray, box: dict, mode: str, margin: float = 0.01) -> None:
    import cv2

    h, w = img.shape[:2]
    x1 = int(max(0, (box["x1"] - margin) * w))
    y1 = int(max(0, (box["y1"] - margin) * h))
    x2 = int(min(w, (box["x2"] + margin) * w))
    y2 = int(min(h, (box["y2"] + margin) * h))
    if x2 <= x1 or y2 <= y1:
        return
    if mode == "blur":
        roi = img[y1:y2, x1:x2]
        k = max(15, (min(roi.shape[:2]) // 4) | 1)
        img[y1:y2, x1:x2] = cv2.GaussianBlur(roi, (k, k), 0)
        return
    # local background: median of a thin ring around the box, falling back to the frame median
    pad = 12
    rx1, ry1, rx2, ry2 = max(0, x1 - pad), max(0, y1 - pad), min(w, x2 + pad), min(h, y2 + pad)
    ring = img[ry1:ry2, rx1:rx2].reshape(-1, 3)
    colour = np.median(ring, axis=0) if ring.size else np.median(img.reshape(-1, 3), axis=0)
    img[y1:y2, x1:x2] = colour.astype(np.uint8)


def mask_mirror_zone(img: np.ndarray, split: float) -> None:
    """Fill the full mirror zone x >= split (all rows) with the median colour of the foreground side."""
    h, w = img.shape[:2]
    sx = int(round(min(max(split, 0.0), 1.0) * w))
    if sx >= w:
        return
    left = img[:, :sx] if sx > 0 else img
    colour = np.median(left.reshape(-1, 3), axis=0)
    img[:, sx:] = colour.astype(np.uint8)


def prepare(
    video: Path,
    out_prefix: Path,
    model,
    mirror: str = "auto",
    crop: bool = False,
    mask_mode: str = "zone",
    conf: float = 0.25,
    detect_every: int = 1,
) -> Dict[str, object]:
    import cv2

    frames, dets, fps = _detect_all(video, model, conf, detect_every)
    selections, info = select_clip(dets, mode=mirror)
    h, w = frames[0].shape[:2] if frames else (0, 0)

    crop_box: Optional[List[int]] = None
    if crop and info.get("mirrorScene") and frames:
        xs1, ys1, xs2, ys2 = [], [], [], []
        for sel in selections:
            for i in sel.selected:
                pass
        sel_boxes = [dets[f][i] for f, sel in enumerate(selections) for i in sel.selected]
        if sel_boxes:
            pad = 0.04
            crop_box = [
                int(max(0.0, min(b["x1"] for b in sel_boxes) - pad) * w),
                int(max(0.0, min(b["y1"] for b in sel_boxes) - pad) * h),
                int(min(1.0, max(b["x2"] for b in sel_boxes) + pad) * w),
                int(min(1.0, max(b["y2"] for b in sel_boxes) + pad) * h),
            ]
            crop_box[2] -= (crop_box[2] - crop_box[0]) % 2
            crop_box[3] -= (crop_box[3] - crop_box[1]) % 2

    out_video = out_prefix.with_suffix(".mp4")
    out_video.parent.mkdir(parents=True, exist_ok=True)
    ow, oh = (crop_box[2] - crop_box[0], crop_box[3] - crop_box[1]) if crop_box else (w, h)
    writer = cv2.VideoWriter(str(out_video), cv2.VideoWriter_fourcc(*"mp4v"), fps, (ow, oh))
    masked_total = 0
    per_frame = []
    for f, (img, sel) in enumerate(zip(frames, selections)):
        out = img.copy()
        if info.get("mirrorScene"):
            drop = list(sel.rejected) + list(sel.others)
            if mask_mode == "zone":
                mask_mirror_zone(out, float(info.get("split", 0.58)))
            else:
                for i in drop:
                    _paint(out, dets[f][i], mask_mode)
            masked_total += len(drop)
        if crop_box:
            out = out[crop_box[1] : crop_box[3], crop_box[0] : crop_box[2]]
        writer.write(out)
        per_frame.append(
            {
                "frame": f,
                "selected": [dets[f][i] for i in sel.selected],
                "rejected": [dets[f][i] for i in sel.rejected],
                "others": [dets[f][i] for i in sel.others],
            }
        )
    writer.release()

    summary = {
        "input": str(video),
        "output": str(out_video),
        "frames": len(frames),
        "fps": fps,
        "mirror": info,
        "maskMode": mask_mode if info.get("mirrorScene") else None,
        "maskedDetections": masked_total,
        "framesWithTwoSelected": sum(1 for s in selections if len(s.selected) == 2),
        "cropBox": crop_box,
        "perFrame": per_frame,
    }
    out_prefix.with_suffix(".selection.json").write_text(json.dumps(summary, indent=1), encoding="utf-8")
    return summary


def main() -> None:
    from ultralytics import YOLO

    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("video", type=Path)
    ap.add_argument("out_prefix", type=Path)
    ap.add_argument("--model", default="/tmp/yolov8n-pose.pt")
    ap.add_argument("--mirror", choices=["auto", "mirror", "off"], default="auto")
    ap.add_argument("--crop", action="store_true", help="crop to the foreground couple's region (mirror scenes only)")
    ap.add_argument(
        "--mask-mode",
        choices=["zone", "boxes", "blur"],
        default="zone",
        help="zone (default): fill the whole mirror zone x >= split; boxes/blur: paint only detected reflections",
    )
    ap.add_argument("--conf", type=float, default=0.25)
    ap.add_argument("--detect-every", type=int, default=1)
    a = ap.parse_args()
    model = YOLO(a.model)
    s = prepare(a.video, a.out_prefix, model, a.mirror, a.crop, a.mask_mode, a.conf, a.detect_every)
    print(
        f"{a.video.name}: mirrorScene={s['mirror'].get('mirrorScene')} frames={s['frames']} "
        f"mask={s['maskMode']} masked={s['maskedDetections']} twoSelected={s['framesWithTwoSelected']}/{s['frames']} -> {s['output']}"
    )


if __name__ == "__main__":
    main()
