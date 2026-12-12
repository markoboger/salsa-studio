package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class SkirtProfileSpec extends AnyFunSuite with Matchers:
  import SkirtDimensions.*

  private val top = SkirtHeight / 2
  private val hem = -SkirtHeight / 2
  private val segments = 64

  /** The vertices Three.js puts on a ring of the circular cone at height y, mapped onto the oval skirt. */
  private def ring(y: Double, radius: Double): Seq[(Double, Double)] =
    (0 until segments).map { i =>
      val th = 2 * math.Pi * i / segments
      val (x, _, z) = ovalVertex(radius * math.sin(th), y, radius * math.cos(th))
      (x, z)
    }

  test("the oval top ring is as wide side to side as before (half width 0.15 m) and shallower front to back") {
    SkirtTopHalfWidth shouldBe 0.15 +- 1e-12
    SkirtTopHalfDepth should be < SkirtTopHalfWidth
    SkirtTopHalfDepth shouldBe TorsoShape.Follower.halfDepth +- 1e-12
    val pts = ring(top, SkirtTopRadius)
    pts.map(p => math.abs(p._1)).max shouldBe 0.15 +- 1e-9
    pts.map(p => math.abs(p._2)).max shouldBe SkirtTopHalfDepth +- 1e-9
    for (x, z) <- pts do
      val u = x / SkirtTopHalfWidth
      val w = z / SkirtTopHalfDepth
      math.sqrt(u * u + w * w) shouldBe 1.0 +- 1e-9
  }

  test("the bottom hem stays a circle of radius 0.26 m") {
    for (x, z) <- ring(hem, SkirtBottomRadius) do math.hypot(x, z) shouldBe 0.26 +- 1e-9
    halfWidthAt(0.0) shouldBe 0.26 +- 1e-12
    halfDepthAt(0.0) shouldBe 0.26 +- 1e-12
  }

  test("the cross-section interpolates linearly and monotonically from the circular hem to the oval top") {
    val n = 20
    for k <- 0 to n do
      val t = k.toDouble / n
      halfWidthAt(t) shouldBe (0.26 + (0.15 - 0.26) * t) +- 1e-12
      halfDepthAt(t) shouldBe (0.26 + (SkirtTopHalfDepth - 0.26) * t) +- 1e-12
      if k > 0 then
        val p = (k - 1).toDouble / n
        halfWidthAt(t) should be < halfWidthAt(p)
        halfDepthAt(t) should be < halfDepthAt(p)
        // the depth shrinks faster than the width, so the ring gets more oval towards the top
        halfDepthAt(t) should be < halfWidthAt(t)
    // a middle ring of the cone with one height segment does not exist, but a vertex halfway up maps by its height
    val (x, y, z) = ovalVertex(0.0, 0.0, (SkirtTopRadius + SkirtBottomRadius) / 2)
    z shouldBe halfDepthAt(0.5) +- 1e-12
  }

  test("the oval is oriented with its width along the lateral axis and its depth along the facing axis") {
    val (x, _, _) = ovalVertex(SkirtTopRadius, top, 0.0)
    x shouldBe SkirtTopHalfWidth +- 1e-12
    val (_, _, z) = ovalVertex(0.0, top, SkirtTopRadius)
    z shouldBe SkirtTopHalfDepth +- 1e-12
  }
