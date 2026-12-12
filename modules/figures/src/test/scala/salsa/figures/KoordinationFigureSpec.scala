package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class KoordinationFigureSpec extends AnyFunSuite with Matchers:
  test("Koordination is registered in the figure list after the BasicStep and compiles") {
    Figures.all.map(_.name) should contain("Koordination")
    Figures.all.head shouldBe Figures.basicStep
    Figures.koordination.name shouldBe "Koordination"
    Figures.koordination.slots.map(_._2) shouldBe Koordination.Counts
    Timeline.compile(Figures.koordination).isRight shouldBe true
  }

  test("the saved selection 'Koordination' is restored by name") {
    Figures.byName("Koordination") shouldBe Some(Figures.koordination)
  }
