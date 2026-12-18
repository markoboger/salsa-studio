package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The shoeprint outlines (ShoeOutline) and how the prints sit on the floor and in the draw order (FootprintLayer). */
class ShoeOutlineSpec extends AnyFunSuite with Matchers:
  import ShoeOutline.Part
  private def out(d: Dancer, f: Foot, p: Part) = ShoeOutline.outline(d, f, p)
  private def minZ(ps: Vector[Vec2]) = ps.map(_.z).min
  private def maxZ(ps: Vector[Vec2]) = ps.map(_.z).max

  test("every part lies within the footprint's length and width") {
    for d <- Dancer.values; f <- Foot.values; p <- Part.values do
      val s  = FootprintShape.of(d)
      val ps = out(d, f, p)
      ps.size should be > 8
      ps.foreach { q =>
        math.abs(q.x) should be <= s.width / 2 + 1e-9
        math.abs(q.z) should be <= s.length / 2 + 1e-9
      }
  }

  test("left and right are mirrored (x negated); the left shoe is counter-clockwise, its outer side at +x") {
    for d <- Dancer.values; p <- Part.values do
      out(d, Foot.Right, p) shouldBe out(d, Foot.Left, p).map(q => Vec2(-q.x, q.z))
      ShoeOutline.area(out(d, Foot.Left, p)) should be > 0.0
      ShoeOutline.area(out(d, Foot.Right, p)) should be < 0.0
    // the outer (little toe) side is wider than the inner side at the ball for the left shoe
    val (o, i) = ShoeOutline.edgeAt(ShoeOutline.FollowerSole, 0.3)
    o should be > 0.0; i should be < 0.0
  }

  test("the heel is separate from the sole, behind it, for both shoes; the follower's shank leaves a wide gap") {
    for d <- Dancer.values do
      val heel = out(d, Foot.Left, Part.Heel)
      val sole = out(d, Foot.Left, Part.Sole)
      maxZ(heel) should be < minZ(sole)
      minZ(heel) should be < -FootprintShape.of(d).length * 0.4
    val fGap = minZ(out(Dancer.Follower, Foot.Left, Part.Sole)) - maxZ(out(Dancer.Follower, Foot.Left, Part.Heel))
    val lGap = minZ(out(Dancer.Leader, Foot.Left, Part.Sole)) - maxZ(out(Dancer.Leader, Foot.Left, Part.Heel))
    fGap should be > 0.06
    fGap should be > lGap
  }

  test("ladies' shoe: narrow, pointed toe, small heel tip; men's shoe: broader, rounded toe, block heel") {
    val fL = FootprintShape.Follower; val lL = FootprintShape.Leader
    ShoeOutline.widthAt(Dancer.Follower, 0.17) should be < ShoeOutline.widthAt(Dancer.Leader, 0.22)
    // pointed: near the tip the ladies' sole is far narrower (relative to its widest) than the men's
    val fTip = ShoeOutline.widthAt(Dancer.Follower, 0.47) / ShoeOutline.widthAt(Dancer.Follower, 0.17)
    val lTip = ShoeOutline.widthAt(Dancer.Leader, 0.47) / ShoeOutline.widthAt(Dancer.Leader, 0.22)
    fTip should be < 0.35
    lTip should be > 0.5
    ShoeOutline.widthAt(Dancer.Follower, 0.5) shouldBe 0.0 +- 1e-9 // a point
    ShoeOutline.widthAt(Dancer.Leader, 0.5) should be > 0.008     // a rounded front
    val fHeel = math.abs(ShoeOutline.area(out(Dancer.Follower, Foot.Left, Part.Heel)))
    val lHeel = math.abs(ShoeOutline.area(out(Dancer.Leader, Foot.Left, Part.Heel)))
    fHeel should be < 0.0006 // a heel tip, far smaller than the block heel (footprints sized to the SMPL-X feet)
    lHeel should be > 0.0010 // a block heel, over 10 cm²
    lHeel should be > 4 * fHeel
    // the men's heel is a clean dress-shoe heel: narrower than the shoe (the earlier nearly shoe-wide heel looked awkward)
    val lh = out(Dancer.Leader, Foot.Left, Part.Heel)
    val lhw = lh.map(_.x).max - lh.map(_.x).min
    lhw should be > 0.4 * lL.width
    lhw should be < 0.65 * lL.width
    // the ladies' heel stays a small separate heel pad, clearly narrower than the men's heel
    val fheel = out(Dancer.Follower, Foot.Left, Part.Heel)
    (fheel.map(_.x).max - fheel.map(_.x).min) should be < lhw
    (fheel.map(_.x).max - fheel.map(_.x).min) should be < 0.3 * fL.width
  }

  test("Tap (ball) and Tipp (toe) are slices of the sole: inside its length, Tipp at the front, Tap behind it") {
    for d <- Dancer.values do
      val sole = out(d, Foot.Left, Part.Sole)
      val ball = out(d, Foot.Left, Part.Ball)
      val toe  = out(d, Foot.Left, Part.Toe)
      minZ(ball) should be >= minZ(sole) - 1e-9
      maxZ(toe) shouldBe maxZ(sole) +- 1e-9
      maxZ(ball) should be <= minZ(toe) + 1e-9
      math.abs(ShoeOutline.area(ball)) should be < math.abs(ShoeOutline.area(sole))
      math.abs(ShoeOutline.area(toe)) should be < math.abs(ShoeOutline.area(ball))
  }

  test("the offset outline (neon ring) lies outside the outline by the offset, for both windings") {
    for d <- Dancer.values; f <- Foot.values; p <- Seq(Part.Sole, Part.Heel) do
      val o  = out(d, f, p)
      val o2 = ShoeOutline.offset(o, 0.005)
      o2.size shouldBe o.size
      math.abs(ShoeOutline.area(o2)) should be > math.abs(ShoeOutline.area(o))
      math.signum(ShoeOutline.area(o2)) shouldBe math.signum(ShoeOutline.area(o))
      o.zip(o2).foreach((a, b) => (b - a).length should be <= 0.005 + 1e-9)
  }

  test("footprint layer: just above the floor and below the slot line top, depth-tested, no depth writes, ordered") {
    FootprintLayer.Height should be > 0.0
    FootprintLayer.Height should be <= 0.002
    FootprintLayer.Height + 4 * FootprintLayer.Lift should be < FootprintLayer.SlotTop
    FootprintLayer.DepthTest shouldBe true // the mannequins' feet and bodies are drawn over the prints
    FootprintLayer.DepthWrite shouldBe false
    FootprintLayer.PolygonOffsetFactor should be < 0.0 // pulled towards the camera: no z-fighting with the floor
    FootprintLayer.PolygonOffsetUnits should be < 0.0
    val order = Vector(FootprintLayer.OrderGhost, FootprintLayer.OrderFill, FootprintLayer.OrderLabel, FootprintLayer.OrderHalo, FootprintLayer.OrderHandle)
    order shouldBe order.sorted
    order.distinct.size shouldBe order.size
  }
