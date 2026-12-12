package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class ParquetFloorSpec extends AnyFunSuite with Matchers:
  private val grid = FloorGrid.default

  test("the grid lines are 43 values from -5.04 to 5.04, spaced exactly one 0.24 m cell") {
    val lines = ParquetFloor.lineCoordinates(grid)
    lines.size shouldBe 43
    lines.head shouldBe -5.04 +- 1e-9
    lines.last shouldBe 5.04 +- 1e-9
    lines.sliding(2).foreach(p => (p(1) - p(0)) shouldBe 0.24 +- 1e-9)
    // the origin is a grid line (42 is even)
    lines.exists(x => math.abs(x) < 1e-9) shouldBe true
  }

  test("cellIndex maps a coordinate to the cell between its grid lines, and a line belongs to the cell on its + side") {
    for k <- 0 until grid.divisions do
      val lo = ParquetFloor.lineCoordinates(grid)(k)
      ParquetFloor.cellIndex(lo + 0.12, grid) shouldBe k
      ParquetFloor.cellIndex(lo + 1e-6, grid) shouldBe k
      ParquetFloor.cellIndex(lo, grid) shouldBe k
    ParquetFloor.cellIndex(5.04, grid) shouldBe grid.divisions - 1
    ParquetFloor.cellIndex(-20, grid) shouldBe 0
    ParquetFloor.cellIndex(20, grid) shouldBe grid.divisions - 1
  }

  test("each cell is rotated 90 degrees against its four neighbours") {
    for i <- 0 until grid.divisions; j <- 0 until grid.divisions do
      val r = ParquetFloor.rotationDeg(i, j)
      Seq(r == 0, r == 90).count(identity) shouldBe 1
      for (di, dj) <- Seq((1, 0), (-1, 0), (0, 1), (0, -1)) do
        val (ni, nj) = (i + di, j + dj)
        if ni >= 0 && nj >= 0 && ni < grid.divisions && nj < grid.divisions then
          math.abs(ParquetFloor.rotationDeg(ni, nj) - r) shouldBe 90
  }

  test("diagonal neighbours share the rotation, so the pattern is a checkerboard") {
    ParquetFloor.rotationDeg(3, 4) shouldBe ParquetFloor.rotationDeg(4, 5)
    ParquetFloor.rotationDeg(3, 4) shouldBe ParquetFloor.rotationDeg(2, 3)
    ParquetFloor.rotationDeg(-1, 0) shouldBe 90
    ParquetFloor.rotationDeg(-1, -1) shouldBe 0
  }

  test("neighbouring cells differ slightly in tone, diagonal cells share it") {
    val light = ParquetFloor.cellColor(0, 0)
    val dark  = ParquetFloor.cellColor(1, 0)
    ParquetFloor.tint(0, 0) shouldBe ParquetFloor.LightTint
    ParquetFloor.tint(1, 0) shouldBe ParquetFloor.DarkTint
    ParquetFloor.cellColor(2, 2) shouldBe light
    ParquetFloor.cellColor(1, 1) shouldBe light
    ParquetFloor.cellColor(0, 1) shouldBe dark
    // darker, but only subtly: between 3 % and 15 %
    val ratio = dark._1.toDouble / light._1
    ratio should be < 0.97
    ratio should be > 0.85
    dark._2 should be < light._2
    dark._3 should be < light._3
  }

  test("the wood is clearly lighter than the dark shoes (0x22)") {
    val (_, _, b) = ParquetFloor.cellColor(1, 0)
    ParquetFloor.cellColor(1, 0)._1 should be > 0x22 + 80
    b should be > 0x22
  }
