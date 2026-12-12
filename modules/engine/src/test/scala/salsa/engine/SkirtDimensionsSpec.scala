package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class SkirtDimensionsSpec extends AnyFunSuite with Matchers:
  test("the skirt top radius is the new value, larger than the old one") {
    SkirtDimensions.SkirtTopRadius shouldBe 0.15 +- 1e-12
    SkirtDimensions.SkirtTopRadius should be > SkirtDimensions.OldTopRadius
  }

  test("the skirt bottom radius and height are unchanged") {
    SkirtDimensions.SkirtBottomRadius shouldBe 0.26 +- 1e-12
    SkirtDimensions.SkirtHeight shouldBe 0.42 +- 1e-12
  }

  test("the skirt top is flush with the hips and not wider than the bottom") {
    SkirtDimensions.SkirtTopRadius shouldBe 0.30 / 2 +- 1e-12
    SkirtDimensions.SkirtTopRadius should be <= SkirtDimensions.SkirtBottomRadius
  }
