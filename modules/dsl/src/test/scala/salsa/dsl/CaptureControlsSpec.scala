package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class CaptureControlsSpec extends AnyFunSuite with Matchers:
  private val standIn  = MotionClip("stand-in", "mocap/standin.glb", durationSeconds = 10.0)
  private val gvhmr    = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 339 / 29.97, fps = 29.97, source = CaptureSource.Gvhmr)
  private val figure   = BasicStep.figure(Position.Closed)
  private val captured = figure.capturedFrom(standIn, firstCountAt = 1.0, secondsPerCount = 0.5)

  test("capture sources are found by their query id") {
    CaptureSource.byId("gvhmr") shouldBe Some(CaptureSource.Gvhmr)
    CaptureSource.byId(" StandIn ") shouldBe Some(CaptureSource.StandIn)
    CaptureSource.byId("kinect") shouldBe None
    standIn.source shouldBe CaptureSource.StandIn
  }

  test("a clip knows its frames and the frame shown at a clip time") {
    gvhmr.frames shouldBe 340
    gvhmr.frameAt(0.0) shouldBe 0
    gvhmr.frameAt(1.2) shouldBe 36
    gvhmr.frameAt(99.0) shouldBe 339
    gvhmr.frameAt(-1.0) shouldBe 0
    an[IllegalArgumentException] should be thrownBy MotionClip("bad", "x.glb", 1.0, fps = 0.0)
  }

  test("without controls the whole figure loops as before") {
    captured.playedCounts shouldBe CountRange(1, 8)
    (0 until 16).foreach(i => captured.clipTimeAt(i * 0.5) shouldBe captured.binding.clipTimeAt(i * 0.5) +- 1e-9)
    captured.countAt(0.0) shouldBe 1
    captured.countAt(7.5) shouldBe 8
    captured.countAt(8.0) shouldBe 1
  }

  test("onCounts(5, 8) plays the second half of the basic and loops it") {
    val back = captured.onCounts(5, 8)
    back.clipTimeAt(0.0) shouldBe captured.binding.clipTimeOfCount(5)
    back.countAt(0.0) shouldBe 5
    back.countAt(3.5) shouldBe 8
    back.countAt(4.0) shouldBe 5
    back.clipTimeAt(4.0) shouldBe back.clipTimeAt(0.0) +- 1e-9
  }

  test("onCounts(1, 4) plays the first half of the basic") {
    val front = captured.onCounts(1, 4)
    front.clipTimeAt(2.0) shouldBe captured.binding.clipTimeOfCount(3)
    front.countAt(5.0) shouldBe 2
  }

  test("count ranges must lie inside the clip's total counts") {
    captured.totalCounts shouldBe 16
    an[IllegalArgumentException] should be thrownBy captured.onCounts(5, 17)
    an[IllegalArgumentException] should be thrownBy captured.onCounts(0, 4)
    an[IllegalArgumentException] should be thrownBy captured.onCounts(6, 5)
    CountRange(5, 8).length shouldBe 4
    CountRange(5, 8).contains(6) shouldBe true
    CountRange(5, 8).contains(4) shouldBe false
  }

  test("multi-bar count ranges play smoothly across bars while reporting 1..8 salsa counts") {
    val full = captured.onCounts(1, 16)
    full.playedCounts shouldBe CountRange(1, 16)
    full.clipTimeAt(0.0) shouldBe 1.0 +- 1e-9
    full.clipTimeAt(8.0) shouldBe 5.0 +- 1e-9
    full.clipTimeAt(15.0) shouldBe 8.5 +- 1e-9
    full.clipTimeAt(16.0) shouldBe 1.0 +- 1e-9
    full.countAt(0.0) shouldBe 1
    full.countAt(7.0) shouldBe 8
    full.countAt(8.0) shouldBe 1
    full.countAt(15.0) shouldBe 8
    val span = captured.onCounts(5, 12)
    span.playedCounts shouldBe CountRange(5, 12)
    span.clipTimeAt(0.0) shouldBe 3.0 +- 1e-9
    span.clipTimeAt(4.0) shouldBe 5.0 +- 1e-9
    span.countAt(0.0) shouldBe 5
    span.countAt(3.0) shouldBe 8
    span.countAt(4.0) shouldBe 1
    span.countAt(7.0) shouldBe 4
    span.countAt(8.0) shouldBe 5
  }

  test("once plays the counts a single time and holds the last pose") {
    val single = captured.onCounts(1, 4).once
    single.clipTimeAt(4.0) shouldBe captured.binding.clipTimeOfCount(5)
    single.clipTimeAt(9.0) shouldBe single.clipTimeAt(4.0)
    single.countAt(9.0) shouldBe 4
    single.isFinishedAt(3.9) shouldBe false
    single.isFinishedAt(4.0) shouldBe true
    single.looped.isFinishedAt(40.0) shouldBe false
  }

  test("a phase offset starts the playback later in the counts") {
    val shifted = captured.phaseShifted(2.0)
    shifted.countAt(0.0) shouldBe 3
    shifted.clipTimeAt(0.0) shouldBe captured.binding.clipTimeOfCount(3)
    shifted.countAt(6.0) shouldBe 1
  }

  test("mirrored toggles the mirror flag and leaves the timing alone") {
    captured.mirrored.controls.mirrored shouldBe true
    captured.mirrored.mirrored.controls.mirrored shouldBe false
    captured.mirrored.clipTimeAt(3.0) shouldBe captured.clipTimeAt(3.0)
  }

  test("onBar takes the same counts from a later bar of the clip") {
    captured.binding.barsInClip shouldBe 2
    captured.onBar(2).clipTimeAt(0.0) shouldBe 1.0 + 8 * 0.5
    captured.onBar(1) shouldBe captured
    an[IllegalArgumentException] should be thrownBy captured.onBar(3)
    an[IllegalArgumentException] should be thrownBy captured.onBar(0)
  }

  test("withClip switches the bodies and keeps figure, timing and controls") {
    val real = captured.onCounts(5, 8).mirrored.withClip(gvhmr)
    real.clip shouldBe gvhmr
    real.figure shouldBe captured.figure
    real.controls shouldBe captured.onCounts(5, 8).mirrored.controls
    real.clipTimeAt(1.0) shouldBe captured.onCounts(5, 8).clipTimeAt(1.0)
    real.name should include("gvhmr")
    an[IllegalArgumentException] should be thrownBy
      figure.capturedFrom(gvhmr, firstCountAt = 9.0, secondsPerCount = 0.5)
  }

  test("a looping capture holds its first count for a slightly negative position instead of jumping to the range end") {
    captured.clipTimeAt(-0.05) shouldBe captured.clipTimeAt(0.0) +- 1e-9
    captured.clipTimeAt(-0.5) shouldBe captured.clipTimeAt(0.0) +- 1e-9
    captured.countAt(-0.05) shouldBe 1
    val back = captured.onCounts(5, 8)
    back.clipTimeAt(-0.1) shouldBe back.clipTimeAt(0.0) +- 1e-9
    // whole loops still wrap as before
    captured.clipTimeAt(8.0) shouldBe captured.clipTimeAt(0.0) +- 1e-9
    captured.clipTimeAt(8.25) shouldBe captured.clipTimeAt(0.25) +- 1e-9
  }
