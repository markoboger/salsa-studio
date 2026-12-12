package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class CucarachaFigureSpec extends AnyFunSuite with Matchers:
  test("Cucaracha is registered in the figure list and compiles") {
    Figures.all.map(_.name) should contain("Cucaracha")
    Figures.all.head shouldBe Figures.basicStep
    Figures.cucaracha.slots.map(_._2) shouldBe Cucaracha.Counts
    Timeline.compile(Figures.cucaracha).isRight shouldBe true
    Timing.values.foreach(t => Timeline.compile(Figures.cucaracha, t).isRight shouldBe true)
  }

  test("the saved selection 'Cucaracha' is restored by name") {
    Figures.byName("Cucaracha") shouldBe Some(Figures.cucaracha)
  }
