package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class GuapeaFigureSpec extends AnyFunSuite with Matchers:
  test("Guapea is registered in the figure list (after the BasicStep, which stays the default) and compiles") {
    Figures.all.map(_.name) should contain("Guapea")
    Figures.all.head shouldBe Figures.basicStep
    Figures.all.map(_.name).distinct.size shouldBe Figures.all.size
    Figures.guapea.name shouldBe "Guapea"
    Figures.guapea.slots.map(_._2) shouldBe Guapea.Counts
    Figures.guapea.followerSlots shouldBe BasicStep.Counts
    Timeline.compile(Figures.guapea).isRight shouldBe true
  }

  test("the saved selection 'Guapea' is restored by name; the other figures are still registered") {
    Figures.byName("Guapea") shouldBe Some(Figures.guapea)
    for n <- List("BasicStep", "Koordination") do Figures.byName(n).map(_.name) shouldBe Some(n)
    Figures.byName("Grundschritt") shouldBe Some(Figures.basicStep)
  }

  test("the BasicStep and Koordination in the list are unchanged by the follower track (no track)") {
    Figures.basicStep.segments.map(_.followerFrom) shouldBe Vector(None)
    Figures.koordination.segments.map(_.followerFrom) shouldBe Vector(None)
    Figures.guapea.segments.map(_.followerFrom) shouldBe Vector(Some(BasicStep.Counts))
  }
