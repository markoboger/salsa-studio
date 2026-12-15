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

  test("the shorter skirt: the hem is raised by 22 % of the length, the top ring stays exactly where it was") {
    import SkirtDimensions.*
    SkirtLengthShare shouldBe 0.78
    (1 - SkirtLength / SkirtHeight) should (be >= 0.20 and be <= 0.25)
    // the top ring: former top (centre -0.14 + SkirtHeight / 2) equals the new top (raised centre + SkirtLength / 2)
    (-0.14 + SkirtCentreRaise + SkirtLength / 2) shouldBe (-0.14 + SkirtHeight / 2) +- 1e-12
    // the hem is SkirtHeight - SkirtLength (9.2 cm) higher
    ((-0.14 + SkirtCentreRaise - SkirtLength / 2) - (-0.14 - SkirtHeight / 2)) shouldBe (SkirtHeight - SkirtLength) +- 1e-12
    // the same flare: the hem radius is the former cone's radius at that height, the top ring's oval is unchanged
    SkirtHemRadius shouldBe halfWidthAt(HemFraction) +- 1e-12
    SkirtHemRadius should (be > SkirtTopRadius and be < SkirtBottomRadius)
    shortOvalVertex(0, SkirtLength / 2, SkirtTopRadius)._3 shouldBe ovalVertex(0, SkirtHeight / 2, SkirtTopRadius)._3 +- 1e-12
    val (_, _, z) = shortOvalVertex(0, -SkirtLength / 2, SkirtHemRadius)
    z shouldBe SkirtHemRadius * halfDepthAt(HemFraction) / halfWidthAt(HemFraction) +- 1e-12
  }
