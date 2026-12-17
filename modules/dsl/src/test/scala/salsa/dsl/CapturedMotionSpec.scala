package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class CapturedMotionSpec extends AnyFunSuite with Matchers:
  private val clip    = MotionClip("test clip", "mocap/test.glb", durationSeconds = 10.0)
  private val figure  = BasicStep.figure(Position.Closed)
  private val binding = CaptureBinding(clip, firstCountAt = 1.0, secondsPerCount = 0.5, counts = 8)

  test("count 1 lies at firstCountAt and each count adds secondsPerCount") {
    binding.clipTimeOfCount(1) shouldBe 1.0
    binding.clipTimeOfCount(5) shouldBe 3.0
    binding.clipTimeAt(2.5) shouldBe 2.25
  }

  test("count positions wrap after the bound counts so the captured bar loops") {
    binding.clipTimeAt(8.0) shouldBe binding.clipTimeAt(0.0)
    binding.clipTimeAt(9.5) shouldBe binding.clipTimeAt(1.5)
    binding.clipTimeAt(-1.0) shouldBe binding.clipTimeAt(7.0)
  }

  test("the source tempo is derived from seconds per count") {
    binding.sourceBpm shouldBe 120.0
    CaptureBinding.atTempo(clip, 1.0, 120.0, 8) shouldBe binding
  }

  test("a binding must fit into the clip") {
    an[IllegalArgumentException] should be thrownBy CaptureBinding(clip, firstCountAt = 7.0, secondsPerCount = 0.5, counts = 8)
    an[IllegalArgumentException] should be thrownBy CaptureBinding(clip, firstCountAt = 0.0, secondsPerCount = 0.0, counts = 8)
  }

  test("shiftedBy moves the loop by whole counts") {
    binding.shiftedBy(2).clipTimeOfCount(1) shouldBe 2.0
  }

  test("capturedFrom binds all counts of the figure and leaves the figure unchanged") {
    val captured = figure.capturedFrom(clip, firstCountAt = 0.5, secondsPerCount = 0.4)
    captured.figure shouldBe figure
    captured.counts shouldBe figure.counts
    captured.binding.counts shouldBe figure.counts
    captured.name should include(figure.name)
  }

  test("a binding with a different number of counts is rejected") {
    an[IllegalArgumentException] should be thrownBy CapturedFigure(figure, binding.copy(counts = 4))
  }

  test("each dancer has its own animation in the clip") {
    clip.animationOf(Dancer.Leader) shouldBe "LeaderCapture"
    clip.animationOf(Dancer.Follower) shouldBe "FollowerCapture"
  }
