package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class VideoWallSpec extends AnyFunSuite with Matchers:
  private val t = VideoWallTiming.GvhmrInput

  test("the GVHMR input video: 340 frames at 30 fps (11.333 s) for the 29.97 fps clip (11.311 s)") {
    t.frames shouldBe 340
    t.videoDuration shouldBe 11.3333 +- 1e-4
    t.frameAt(339 / (30000.0 / 1001)) shouldBe 339
  }

  test("a clip time maps to the middle of the same frame in the video, and back") {
    for f <- 0 until 340 do
      val clip = f / t.clipFps
      t.frameAt(clip) shouldBe f
      t.videoTimeOf(clip) shouldBe (f + 0.5) / 30.0 +- 1e-12
      t.videoFrameAt(t.videoTimeOf(clip)) shouldBe f
      t.clipTimeOfVideo(t.videoTimeOf(clip)) shouldBe clip +- 1e-12
  }

  test("times outside the clip clamp to the first and last frame; NaN shows frame 0") {
    t.frameAt(-3.0) shouldBe 0
    t.frameAt(99.0) shouldBe 339
    t.videoTimeOf(99.0) should be < t.videoDuration
    t.frameAt(Double.NaN) shouldBe 0
  }

  test("seek only when another frame is shown and no seek is in flight; sync error in seconds") {
    val clip = 72 / t.clipFps // count 5 of the GVHMR calibration
    VideoWallSync.needsSeek(t, t.videoTimeOf(clip), clip, seeking = false) shouldBe false
    VideoWallSync.needsSeek(t, t.videoTimeOf(clip) + 1.0 / 30, clip, seeking = false) shouldBe true
    VideoWallSync.needsSeek(t, 0.0, clip, seeking = true) shouldBe false
    VideoWallSync.inSync(t, 72.1 / 30, clip) shouldBe true
    VideoWallSync.syncError(t, 72.5 / 30, clip) shouldBe 0.0 +- 1e-12
    VideoWallSync.syncError(t, 73.5 / 30, clip) shouldBe 1.0 / 30 +- 1e-12
  }

  test("the unified count clock drives the video frames: 138 bpm, Video 193, range 5-8, bar 2, once, phase") {
    val clip = MotionClip("gvhmr", "mocap/x.glb", durationSeconds = 339 / t.clipFps, fps = t.clipFps, source = CaptureSource.Gvhmr)
    val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)
    val c    = CaptureSettings(BodyModel.FlowHmrClothedCapture).withRange(5, 8).onBar(2).withOnce(true).withPhase(0.5).applyTo(base)
    // count 5 of bar 2 plus half a count: frame of 1.161 + (8 + 4.5) * 0.3111 s
    t.frameAt(c.clipTimeAt(0.0)) shouldBe math.round((1.161 + 12.5 * 0.3111) * t.clipFps).toInt
    // once: past the end the video holds the range's last pose
    t.frameAt(c.clipTimeAt(10.0)) shouldBe t.frameAt(c.clipTimeAt(3.5))
    for bpm <- Seq(138.0, 60.0 / 0.3111) do
      val p = CapturePlayback.start(base, time = 0.0, bpm = Some(bpm))
      val frames = (0 until 50).map(i => t.frameAt(p.clipTimeAt(i * 0.02)))
      frames.sliding(2).forall(w => w(1) >= w(0)) shouldBe true // the video only runs forward while playing
      if bpm > 190 then t.videoTimeOf(p.clipTimeAt(1.0)) - t.videoTimeOf(p.clipTimeAt(0.0)) shouldBe 1.0 +- 0.05 // video speed
  }

  test("the default wall runs parallel to the slot line at the dancers' feet, behind the couple, on the floor, 16:9") {
    val l   = VideoWallLayout.Default
    val cam = VideoWallLayout.DefaultCamera
    l shouldBe VideoWallLayout.parallelToSlot()
    l.yaw shouldBe 0.0
    l.edge shouldBe VideoWallLayout.SlotDirection // parallel to the slot (world x axis)
    l.normal shouldBe Vec3(0, 0, 1)               // facing the dancers and the camera (+z)
    l.center.x shouldBe 0.0                       // centred on the couple's slot
    l.center.z shouldBe -VideoWallLayout.DefaultDistance
    l.bottom shouldBe 0.0 +- 1e-12
    l.height shouldBe 2.8
    l.width / l.height shouldBe 16.0 / 9.0 +- 1e-12
    // both ends of the wall are equally far behind the slot line
    val ends = Seq(l.center + l.edge * (l.width / 2), l.center - l.edge * (l.width / 2))
    ends.map(_.z).distinct.size shouldBe 1
    // the camera sees its front, and the couple (within 1 m of the origin) is between camera and wall
    l.normal.dot((cam.position - l.center).copy(y = 0).normalized) should be > 0.99
    for p <- Seq(Vec3(1, 0, 1), Vec3(-1, 0, -1), Vec3(1, 0, -1)) do
      VideoWallLayout.depth(cam, p) should be < ends.map(VideoWallLayout.depth(cam, _)).min - 1.0
  }

  test("a wall facing a camera is still available (behind the target, normal towards the camera)") {
    val l = VideoWallLayout.behind()
    val cam = VideoWallLayout.DefaultCamera
    l.normal.dot((cam.position - l.center).copy(y = 0).normalized) shouldBe 1.0 +- 1e-9
    VideoWallLayout.depth(cam, l.center) should be > VideoWallLayout.depth(cam, cam.target) + 2.5
  }

  test("the video wall setting: on by default for capture models and SMPL-X Neutral (Clothed), switchable everywhere") {
    BodyModel.values.filter(_.videoWallByDefault).toSet shouldBe (BodyModel.values.filter(_.isCapture).toSet + BodyModel.SmplxClothed)
    CaptureSettings.Default.videoWall shouldBe true // FlowHMR (Clothed, Capture) starts with the wall on
    CaptureSettings(BodyModel.Mannequin).videoWall shouldBe false // the mannequins start without it
    CaptureSettings(BodyModel.Mannequin).withVideoWall(true).showsVideoWall shouldBe true // but it can be switched on
    CaptureSettings(BodyModel.SmplxClothed).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.FlowHmrClothedCapture).showsVideoWall shouldBe true
    CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(false).showsVideoWall shouldBe false
    // a new body model starts with its own default
    CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(false).withModel(BodyModel.SmplxClothed).videoWall shouldBe true
    CaptureSettings(BodyModel.SmplxClothed).withModel(BodyModel.Mannequin).videoWall shouldBe false
    CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(false).withModel(BodyModel.FlowHmrClothedCapture).videoWall shouldBe false
  }

  test("the video wall setting persists only a hand-made choice") {
    CaptureSettings.encodeParts(CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(false)) should contain ("cv=0")
    CaptureSettings.encodeParts(CaptureSettings(BodyModel.Mannequin).withVideoWall(true)) should contain ("cv=1")
    CaptureSettings.encodeParts(CaptureSettings(BodyModel.FlowHmrClothedCapture).withVideoWall(true)).exists(_.startsWith("cv")) shouldBe false
    CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed", "cv" -> "0")).videoWall shouldBe false
    CaptureSettings.decodeParts(Map("cm" -> "mannequin", "cv" -> "1")).videoWall shouldBe true
    CaptureSettings.decodeParts(Map("cm" -> "flowhmr-clothed")).videoWall shouldBe true
    CaptureSettings.decodeParts(Map("cm" -> "smplx-clothed")).videoWall shouldBe true
    CaptureSettings.decodeParts(Map("cm" -> "mannequin")).videoWall shouldBe false
  }

  test("procedural DSL beats run the wall on the capture's count schedule, looping counts 1-8") {
    val first = 1.161; val spc = 0.3111
    t.beatClipTime(0.0, first, spc) shouldBe first
    t.beatClipTime(4.0, first, spc) shouldBe first + 4 * spc +- 1e-12 // count 5
    t.beatClipTime(7.5, first, spc) shouldBe first + 7.5 * spc +- 1e-12
    t.beatClipTime(8.0, first, spc) shouldBe first +- 1e-12 // next bar: count 1 again
    t.beatClipTime(13.25, first, spc) shouldBe first + 5.25 * spc +- 1e-12
    t.beatClipTime(-1.0, first, spc) shouldBe first + 7 * spc +- 1e-12 // the lead-in counts as count 8
    t.beatClipTime(Double.NaN, first, spc) shouldBe first
    // every count of the DSL bar shows its own video frame, increasing through the bar
    val frames = (0 until 32).map(i => t.frameAt(t.beatClipTime(i * 0.25, first, spc)))
    frames.sliding(2).forall(w => w(1) > w(0)) shouldBe true
    frames.last should be < t.frames
  }

  test("the video's audio plays at bpm / video tempo, clamped to the safe range, paused when not playable") {
    val src = 60.0 / 0.3111 // 192.86 bpm, the dancers' tempo in the GVHMR take
    VideoAudioSync.rate(src, src) shouldBe 1.0 +- 1e-12
    VideoAudioSync.rate(138, src) shouldBe 138 / src +- 1e-12
    VideoAudioSync.rate(60, src) shouldBe 0.5
    VideoAudioSync.rate(500, src) shouldBe 2.0
    VideoAudioSync.playableAt(138, src) shouldBe true
    VideoAudioSync.playableAt(90, src) shouldBe false
    VideoAudioSync.shouldPlay(clockRunning = true, wallShown = true, audioOn = true, 138, src) shouldBe true
    VideoAudioSync.shouldPlay(clockRunning = false, wallShown = true, audioOn = true, 138, src) shouldBe false
    VideoAudioSync.shouldPlay(clockRunning = true, wallShown = false, audioOn = true, 138, src) shouldBe false
    VideoAudioSync.shouldPlay(clockRunning = true, wallShown = true, audioOn = false, 138, src) shouldBe false
    VideoAudioSync.shouldPlay(clockRunning = true, wallShown = true, audioOn = true, 80, src) shouldBe false
  }

  test("the audio follows the clip time and is resynced beyond 80 ms of drift") {
    VideoAudioSync.audioTimeOf(2.5) shouldBe 2.5
    VideoAudioSync.audioTimeOf(-1) shouldBe 0.0
    VideoAudioSync.audioTimeOf(Double.NaN) shouldBe 0.0
    VideoAudioSync.needsResync(2.55, 2.5) shouldBe false
    VideoAudioSync.needsResync(2.59, 2.5) shouldBe true
    VideoAudioSync.drift(2.4, 2.5) shouldBe 0.1 +- 1e-12
    // at 138 bpm the clip time runs at 138 / 192.86 of real time: one second of playback = rate seconds of audio
    val clip = MotionClip("gvhmr", "mocap/x.glb", durationSeconds = 339 / t.clipFps, fps = t.clipFps, source = CaptureSource.Gvhmr)
    val base = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)
    val p = CapturePlayback.start(base, time = 0.0, bpm = Some(138.0))
    (p.clipTimeAt(1.0) - p.clipTimeAt(0.0)) shouldBe VideoAudioSync.rate(138, 60 / 0.3111) +- 1e-6
  }

  test("the video audio setting: on by default, persisted when muted") {
    CaptureSettings.Default.videoAudio shouldBe true
    CaptureSettings.encodeParts(CaptureSettings.Default.withVideoAudio(false)) should contain ("ca=0")
    CaptureSettings.decodeParts(Map("ca" -> "0")).videoAudio shouldBe false
    CaptureSettings.decodeParts(Map.empty).videoAudio shouldBe true
  }

  test("the Crossbody Lead video: 379 frames at 30 fps (12.633 s) for the 29.97 fps clip (12.6126 s), frame by frame") {
    val c = VideoWallTiming.GvhmrCrossbodyLead
    c.frames shouldBe 379
    c.videoDuration shouldBe 12.6333 +- 1e-4
    c.frameAt(12.6126) shouldBe 378
    c.frameAt(99.0) shouldBe 378 // not clamped at the Basic Step's 340 frames
    for f <- Seq(0, 100, 339, 340, 378) do c.videoFrameAt(c.videoTimeOf(f / c.clipFps)) shouldBe f
    VideoWallTiming.of(CaptureTake.CrossbodyLead) shouldBe c
    VideoWallTiming.of(CaptureTake.BasicStep) shouldBe VideoWallTiming.GvhmrInput
  }

  test("the Crossbody Lead's music follows its count clock: 190.4 bpm native, 138 bpm at rate 0.725") {
    val src = 60.0 / 0.3152
    VideoAudioSync.rate(src, src) shouldBe 1.0 +- 1e-12
    VideoAudioSync.rate(138, src) shouldBe 138 / src +- 1e-12
    VideoAudioSync.playableAt(138, src) shouldBe true
  }

  test("Spot Turn (265 frames) and She Goes, He Goes, She Goes (317 frames) video timings") {
    val st = VideoWallTiming.of(CaptureTake.SpotTurn)
    st.frames shouldBe 265
    st.frameAt(99.0) shouldBe 264
    for f <- Seq(0, 100, 264) do st.videoFrameAt(st.videoTimeOf(f / st.clipFps)) shouldBe f

    val sg = VideoWallTiming.of(CaptureTake.SheGoes)
    sg.frames shouldBe 317
    sg.frameAt(99.0) shouldBe 316
    for f <- Seq(0, 100, 316) do sg.videoFrameAt(sg.videoTimeOf(f / sg.clipFps)) shouldBe f
  }

  test("Behind-the-Back Hand Change, Spot Turn (362 frames) and Inside Turn (373 frames) video timings") {
    val btb = VideoWallTiming.of(CaptureTake.BehindTheBackSpotTurn)
    btb.frames shouldBe 362
    btb.frameAt(99.0) shouldBe 361
    for f <- Seq(0, 100, 361) do btb.videoFrameAt(btb.videoTimeOf(f / btb.clipFps)) shouldBe f

    val it = VideoWallTiming.of(CaptureTake.InsideTurn)
    it.frames shouldBe 373
    it.frameAt(99.0) shouldBe 372
    for f <- Seq(0, 100, 372) do it.videoFrameAt(it.videoTimeOf(f / it.clipFps)) shouldBe f
  }
