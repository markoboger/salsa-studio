package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class CapturePlaybackControlsSpec extends AnyFunSuite with Matchers:
  private val clip     = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 339 / 29.97, fps = 29.97, source = CaptureSource.Gvhmr)
  private val captured = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.2, secondsPerCount = 0.434)

  test("the studio tempo drives a count range of the captured clip") {
    val p    = CapturePlayback.start(captured.onCounts(5, 8), time = 0.0, bpm = Some(180.0))
    val beat = 60.0 / 180.0
    p.countAt(0.01) shouldBe 5
    p.countAt(3 * beat + 0.01) shouldBe 8
    p.countAt(4 * beat + 0.01) shouldBe 5
    p.clipTimeAt(beat) shouldBe captured.binding.clipTimeOfCount(6) +- 1e-9
    p.playbackRate shouldBe 180.0 / captured.binding.sourceBpm +- 1e-9
  }

  test("a playback that runs once ends on the last counted pose") {
    val p = CapturePlayback.start(captured.onCounts(1, 4).once, time = 10.0)
    p.isFinishedAt(10.0 + 3.9 * 0.434) shouldBe false
    p.isFinishedAt(10.0 + 4.0 * 0.434 + 1e-6) shouldBe true
    p.clipTimeAt(100.0) shouldBe captured.binding.clipTimeOfCount(5) +- 1e-9
    p.countAt(100.0) shouldBe 4
  }

  test("the frame shown follows the capture's frame rate") {
    val p = CapturePlayback.start(captured, time = 0.0)
    p.frameAt(0.0) shouldBe 36
    p.frameAt(4 * 0.434) shouldBe clip.frameAt(1.2 + 4 * 0.434)
  }

  test("bar 2 and a phase offset move through later frames of the clip") {
    val p = CapturePlayback.start(captured.onBar(2).phaseShifted(1.0), time = 0.0)
    p.clipTimeAt(0.0) shouldBe 1.2 + 9 * 0.434 +- 1e-9
    p.countAt(0.0) shouldBe 2
  }
