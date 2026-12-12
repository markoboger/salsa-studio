package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class FloorGridSpec extends AnyFunSuite with Matchers:
  private val grid = FloorGrid.default

  test("each grid cell is one foot length") {
    grid.cellSize shouldBe FloorGrid.FootLength +- 1e-12
    FloorGrid.FootLength shouldBe 0.24
  }

  test("the grid keeps about its original size: within one cell of the original 10 m") {
    math.abs(grid.size - FloorGrid.OriginalSize) should be <= grid.cellSize
  }

  test("the fitted grid has 42 divisions and is 10.08 m wide") {
    grid.divisions shouldBe 42
    grid.size shouldBe 10.08 +- 1e-9
  }

  test("fit rounds the division count and keeps cells exactly one foot length") {
    val g = FloorGrid.fit(1.0, 0.3)
    g.divisions shouldBe 3
    g.cellSize shouldBe 0.3 +- 1e-12
    math.abs(g.size - 1.0) should be <= 0.3
    FloorGrid.fit(2.0, 0.5) shouldBe GridSpec(2.0, 4)
  }
