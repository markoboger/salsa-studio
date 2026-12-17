# Motion capture spike: video -> dummies (GLB) -> Salsa Studio -> DSL

Spike branch `spike/mocap-dsl-pipeline`. Nothing here touches the studio itself (index.html, project `web`, `Figures.scala`, `BasicStep.scala`).

1. **Capture** (`pose_capture.py`): YOLO11m-pose finds and tracks the two dancers, YOLO11m-seg masks the partner out of each
   dancer's crop, MediaPipe Pose Landmarker (heavy) lifts each dancer to 33 3D landmarks (metres). Stand-in for RGB MoCap/GVHMR
   until the SMPL-X body model is registered.
   `python pose_capture.py VIDEO.mp4 pose_landmarker_heavy.task OUT.pose.json`
2. **Joints** (`prepare_joints.py`): fills gaps, smooths, converts to Blender Z-up metres, adds approximate floor travel, floor at z = 0.
3. **Dummies** (`build_dummies.py`, Blender 4.5 headless): two 14-bone armatures (Hips, Spine, Neck, Head, Left/Right Arm, ForeArm,
   UpLeg, Leg, Foot), one cylinder/sphere per bone, baked animations `LeaderCapture` and `FollowerCapture`, exported as GLB.
   `blender -b --factory-startup --python build_dummies.py -- OUT.joints.json web/public/mocap/salsa_basic_capture.glb`
4. **Viewer** (`web/mocap.html`, sbt project `mocapSpike`): `cd web && npx vite --config vite.mocap.config.js --port 5174`,
   open `/mocap.html` (query: `figure=`, `bpm=`, `count=`). The studio's own dev server on 5173 is not involved.
5. **DSL** (`salsa.dsl.CapturedMotion`, `salsa.figures.CapturedFigures`, `salsa.engine.CapturePlayback`):
   `Figures.basicStep.capturedFrom(clip, firstCountAt = 1.2, secondsPerCount = 0.434)` binds the captured bar to the figure's
   counts; the studio tempo drives the count position, the binding maps it to clip time.

GLB files and videos are local test assets and are not committed (`*.glb`, `web/public/mocap/` are ignored).
