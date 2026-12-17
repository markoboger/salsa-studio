package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class CapturePlaybackSpec extends AnyFunSuite with Matchers:
  private val clip     = MotionClip("test clip", "mocap/test.glb", durationSeconds = 10.0)
  private val captured = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.0, secondsPerCount = 0.5)

  test("at the video's own tempo the clip runs in real time from count 1") {
    val p = CapturePlayback.start(captured, time = 100.0)
    p.playbackRate shouldBe 1.0
    p.clipTimeAt(100.0) shouldBe 1.0
    p.clipTimeAt(101.0) shouldBe 2.0
    p.countAt(101.0) shouldBe 3
  }

  test("a faster studio tempo moves through the clip faster and still lands on the counts") {
    val p = CapturePlayback.start(captured, time = 0.0, bpm = Some(180.0))
    p.playbackRate shouldBe 1.5
    p.clipTimeAt(60.0 / 180.0 * 4) shouldBe captured.binding.clipTimeOfCount(5) +- 1e-9
    p.countAt(60.0 / 180.0 * 4 + 0.01) shouldBe 5
  }

  test("the captured bar loops after the figure's counts") {
    val p = CapturePlayback.start(captured, time = 0.0)
    p.clipTimeAt(8 * 0.5) shouldBe p.clipTimeAt(0.0) +- 1e-9
    p.countAt(8 * 0.5) shouldBe 1
  }

  test("changing the tempo keeps the clip position continuous") {
    val p = CapturePlayback.start(captured, time = 0.0)
    val q = p.withBpm(90.0, at = 1.3)
    q.clipTimeAt(1.3) shouldBe p.clipTimeAt(1.3) +- 1e-9
    q.playbackRate shouldBe 0.75
  }
