package salsa.figures

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FiguresSpec extends AnyFunSuite with Matchers:
  test("every figure compiles for On1 and On2") {
    for f <- Figures.all; t <- Timing.values do
      withClue(f.name) { Timeline.compile(f, t).isRight shouldBe true }
  }

  test("basic is one 8-count in closed position") {
    val t = Timeline.compileOrThrow(Figures.basic)
    t.beats shouldBe 8
    t.frames.map(_.position).toSet shouldBe Set(Position.Closed)
  }

  test("figure names are unique (used to restore the selection after reload)") {
    Figures.all.map(_.name).distinct.size shouldBe Figures.all.size
  }
