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

6. **Real GVHMR capture** (`build_gvhmr_capture.py`, Blender 5.3 headless): imports the RGB MoCap GVHMR `motion.bvh` of both
   dancers (Humanoid52 rigs, 52 bones), maps each person through its `scene_camera.json` world_to_camera into one shared world
   (partner spacing and facing as in the video), turns the couple so the video camera looks along -Z, puts the floor at y = 0 and
   exports `LeaderCapture` (person_0002, Nick) / `FollowerCapture` (person_0001, Melissa) at 29.97 fps plus a `.meta.json`.
   `blender -b --factory-startup --python build_gvhmr_capture.py -- PEOPLE_DIR 000000000_000000340 OUT.glb OUT.meta.json --leader person_0002 --follower person_0001`
   The GLB lives on /Volumes/ORICO/rgb-mocap-prototype/output and is symlinked into `web/public/mocap/` (ignored).
   DSL: `CapturedFigures.basicStepGvhmrCapture` (= `basicStepCapture.withClip(basicStepGvhmrClip)`), controls
   `.onCounts(5, 8)`, `.onBar(2)`, `.once`, `.mirrored`, `.phaseShifted(1.0)`; viewer query `clip=gvhmr|standin`, `from=`, `to=`,
   `bar=`, `once=1`, `mirror=1`, `phase=`. The viewer opens the GVHMR capture by default.
   Checks: `cd web && npm run test:mocap` (GLB vs. DSL metadata, headless muted Chromium on http://127.0.0.1:5174/mocap.html).
7. **Beat calibration** (`calibrate_gvhmr_beat.py`, numpy): the leader's foot landings (L fwd = 1, L close = 3, R back = 5,
   R close = 7) of four bars; the break steps 1 and 5 give count 1 = 1.161 s, 0.3111 s per count (192.8 bpm, 36 ms RMS), cross-checked
   by the pelvis cycle of both dancers (0.310 / 0.308 s per count). Writes `salsa_basic_gvhmr_beat.json` next to the GLB.
8. **Count + music clock** (`SpikeTransport`, `CaptureBeatSchedule`, `CaptureAudioCursor`, `SpikeAudio`): one CapturePlayback drives
   both AnimationMixers, the Bar/Count indicator and the clave/conga/campana + spoken counts (samples/), so range, bar, once, phase
   and tempo changes move picture and sound together. HUD: Play/Pause (space), BPM slider/input (138 default, Video = measured),
   Counts 1-8 / 1-4 / 5-8 / from-to, Bar 1-4, once, phase, mirrored, Clip, Audio on/off (off by default), rhythm, counts, DE/ES.

GLB files and videos are local test assets and are not committed (`*.glb`, `web/public/mocap/` are ignored).
