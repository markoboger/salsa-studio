package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class CapturedFiguresSpec extends AnyFunSuite with Matchers:
  test("the captured basic step binds the DSL's BasicStep unchanged") {
    CapturedFigures.basicStepCapture.figure shouldBe Figures.basicStep
    CapturedFigures.basicStepCapture.counts shouldBe Figures.basicStep.counts
  }

  test("the bound counts fit into the captured clip") {
    val b = CapturedFigures.basicStepCapture.binding
    b.clipTimeAt(b.counts - 1e-6) should be <= CapturedFigures.basicStepClip.durationSeconds
  }

  test("captured figures are found by their figure name") {
    CapturedFigures.byName(Figures.basicStep.name) shouldBe Some(CapturedFigures.basicStepCapture)
    CapturedFigures.byName("no such figure") shouldBe None
  }
