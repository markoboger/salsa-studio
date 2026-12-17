package salsa.mocap

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.CaptureSource
import salsa.figures.CapturedFigures

class SpikeSettingsControlsSpec extends AnyFunSuite with Matchers:
  private val real    = CapturedFigures.basicStepGvhmrCapture
  private val standIn = CapturedFigures.basicStepCapture
  private def viewer(q: String) = SpikeSettings.fromQuery(q, CapturedFigures.viewerOrder)

  test("the viewer opens the real GVHMR capture by default") {
    viewer("").captured shouldBe real
    viewer("").captured.clip.source shouldBe CaptureSource.Gvhmr
  }

  test("clip= switches between the GVHMR capture and the stand-in") {
    viewer("?clip=standin").captured shouldBe standIn
    viewer("?clip=gvhmr").captured shouldBe real
    SpikeSettings.fromQuery("?clip=gvhmr").captured shouldBe real
    viewer("?clip=unknown").captured shouldBe real
  }

  test("from/to slice the counts; invalid ranges are ignored") {
    viewer("?from=5&to=8").captured shouldBe real.onCounts(5, 8)
    viewer("?to=4").captured shouldBe real.onCounts(1, 4)
    viewer("?from=6&to=12").captured shouldBe real.onCounts(6, 12)
    viewer("?from=6&to=99").captured shouldBe real
    viewer("?from=x").captured shouldBe real.onCounts(1, 8)
  }

  test("bar, once, mirror and phase are read from the query") {
    val s = viewer("?bar=2&from=1&to=4&once=1&mirror=1&phase=0.5&bpm=150")
    s.captured shouldBe real.onBar(2).onCounts(1, 4).once.mirrored.phaseShifted(0.5)
    s.bpm shouldBe 150.0
    viewer("?bar=9").captured shouldBe real
    viewer("?mirror=0").captured.controls.mirrored shouldBe false
    viewer("?mirror").captured.controls.mirrored shouldBe true
  }

  test("the controls are described for the info line") {
    SpikeSettings.describe(real) shouldBe "counts 1-8"
    SpikeSettings.describe(real.phaseShifted(0.5)) shouldBe "counts 1-8, phase +0.5"
    SpikeSettings.describe(real.onCounts(5, 8).once.mirrored.phaseShifted(1.0)) shouldBe "counts 5-8, once, mirrored, phase +1"
  }

  test("the GVHMR dancers' animations are picked in leader, follower order") {
    SpikeSettings.dancerAnimations(real, Seq("FollowerCapture", "LeaderCapture")) shouldBe Seq("LeaderCapture", "FollowerCapture")
  }
