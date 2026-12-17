package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class GvhmrCaptureSpec extends AnyFunSuite with Matchers:
  private val clip = CapturedFigures.basicStepGvhmrClip
  private val real = CapturedFigures.basicStepGvhmrCapture

  test("the GVHMR clip describes the exported GLB (340 video frames at 29.97 fps, one animation per dancer)") {
    clip.source shouldBe CaptureSource.Gvhmr
    clip.asset shouldBe "mocap/salsa_basic_gvhmr_capture.glb"
    clip.frames shouldBe 340
    clip.fps shouldBe 29.97 +- 0.001
    clip.durationSeconds shouldBe 11.3113 +- 1e-4
    clip.animationOf(Dancer.Leader) shouldBe "LeaderCapture"
    clip.animationOf(Dancer.Follower) shouldBe "FollowerCapture"
  }

  test("the real capture binds the unchanged BasicStep with the measured beat: count 1 at 1.161 s, 0.3111 s per count") {
    real.figure shouldBe Figures.basicStep
    real.binding.firstCountAt shouldBe 1.161
    real.binding.secondsPerCount shouldBe 0.3111
    real.binding.sourceBpm shouldBe 192.86 +- 0.01
    real.clip.frameAt(real.binding.clipTimeOfCount(1)) shouldBe 35
    real.clip.frameAt(real.binding.clipTimeOfCount(5)) shouldBe 72
  }

  test("the measured beat is not the stand-in's guess (138 bpm was about 1.4 times too slow)") {
    CapturedFigures.basicStepCapture.binding.sourceBpm / real.binding.sourceBpm shouldBe 0.717 +- 0.001
    CapturedFigures.viewerDefaultBpm shouldBe 138.0
  }

  test("four full bars of the basic fit into the GVHMR clip") {
    real.binding.barsInClip shouldBe 4
    noException should be thrownBy real.onBar(4)
    an[IllegalArgumentException] should be thrownBy real.onBar(5)
    real.onBar(4).binding.clipTimeOfCount(8) should be <= clip.durationSeconds
  }

  test("both captures are offered; the viewer opens the GVHMR capture first") {
    CapturedFigures.all should contain allOf (CapturedFigures.basicStepCapture, real)
    CapturedFigures.viewerOrder.head shouldBe real
    CapturedFigures.bySource(CaptureSource.Gvhmr) shouldBe List(real)
    CapturedFigures.bySource(CaptureSource.StandIn) shouldBe List(CapturedFigures.basicStepCapture)
    CapturedFigures.byName(real.name) shouldBe Some(real)
  }
