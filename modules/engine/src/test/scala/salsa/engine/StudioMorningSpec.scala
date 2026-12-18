package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Tests for the morning requests of 18 Dec 2026: footprints in the size of the SMPL-X Neutral feet, completed vs
  * upcoming footprint style, hair, the loop closure of captured motions, and the top view hiding the models. */
class StudioMorningSpec extends AnyFunSuite with Matchers:

  test("footprints have about the size of the SMPL-X Neutral shoe soles (~0.25-0.27 m long, ~0.10-0.11 m wide, narrower than the foot bounding box)") {
    for (s, len, wid) <- Seq((FootprintShape.Leader, 0.268, 0.108), (FootprintShape.Follower, 0.252, 0.100)) do
      s.length shouldBe len +- 0.02
      s.width shouldBe wid +- 0.008
    FootprintShape.Leader.width should be < 0.12   // the shoe sole, not the 0.135 m ankle/foot bounding box
    FootprintShape.Follower.width should be < 0.11
    FootprintShape.Leader.length should be >= FootprintShape.Follower.length
  }

  test("completed footprints are filled and less transparent; upcoming ones are outlines, clearer the nearer") {
    def fp(status: FootprintStatus, stance: Boolean = false) =
      Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(0, 0), 0.0, FootContact.Whole, status, Vector.empty, stance = stance)
    FootprintStyle.outlineOnly(fp(FootprintStatus.Completed)) shouldBe false
    FootprintStyle.outlineOnly(fp(FootprintStatus.Planned, stance = true)) shouldBe false
    FootprintStyle.outlineOnly(fp(FootprintStatus.Planned)) shouldBe true
    FootprintStyle.CompletedOpacity should be >= 0.7
    FootprintStyle.outlineOpacity(fp(FootprintStatus.Planned).copy(strength = MotionFootprints.upcomingStrength(1))) should be > FootprintStyle.outlineOpacity(fp(FootprintStatus.Planned).copy(strength = MotionFootprints.upcomingStrength(3)))
    FootprintStyle.outlineOpacity(fp(FootprintStatus.Planned).copy(strength = MotionFootprints.upcomingStrength(3))) should be > FootprintStyle.outlineOpacity(fp(FootprintStatus.Planned).copy(strength = MotionFootprints.upcomingStrength(6)))
  }

  test("hair: no hair for the leader, long straight hair for the follower down to the shoulder blades, clear of her eyes and face") {
    HairStyle.pieces(Dancer.Leader) shouldBe empty
    val long = HairStyle.pieces(Dancer.Follower)
    val curtains = long.collect { case c: HairPiece.Curtain => c }
    curtains should not be empty
    curtains.map(_.bottomY).min should be <= -0.30
    val caps = long.collect { case c: HairPiece.Crop => c }
    caps should have size 1
    long.exists(_.isInstanceOf[HairPiece.Ellipsoid]) shouldBe false // a full ellipsoid cap would cover the eyes
    val cap = caps.head
    cap.hairlineFront should be < cap.hairlineSide
    cap.hairlineSide should be < cap.hairlineBack
    // the front hairline stays on the forehead, above the eyebrows
    val frontY = cap.center.y + cap.radii.y * math.cos(cap.hairlineFront)
    frontY should be > 0.09
    // seen from the front, no hair in front of the eyes / face: for points on the face (eyes y ~0.045, z ~0.078,
    // forehead, cheeks) the hair surface of the cap lies behind the skin or does not exist there
    def capCoversFromFront(x: Double, y: Double, z: Double): Boolean =
      val dx = (x - cap.center.x) / cap.radii.x
      val dy = (y - cap.center.y) / cap.radii.y
      val q  = 1 - dx * dx - dy * dy
      if q <= 0 then false
      else
        val zFront = cap.center.z + cap.radii.z * math.sqrt(q)
        if zFront <= z then false // hair behind the skin
        else
          val theta = math.acos(math.max(-1.0, math.min(1.0, dy)))
          val phi   = math.atan2(dx, (zFront - cap.center.z) / cap.radii.z)
          theta <= HairStyle.hairlineAt(cap.hairlineFront, cap.hairlineSide, cap.hairlineBack, phi)
    def curtainCoversFromFront(c: HairPiece.Curtain, x: Double, y: Double, z: Double): Boolean =
      val cy = (c.topY + c.bottomY) / 2
      val q  = 1 - (x / c.halfWidth) * (x / c.halfWidth) - ((y - cy) / ((c.topY - c.bottomY) / 2)) * ((y - cy) / ((c.topY - c.bottomY) / 2))
      q > 0 && c.backZ + c.thickness / 2 * math.sqrt(q) > z
    val facePoints = Seq(
      (0.022, 0.045, 0.078), (-0.044, 0.045, 0.078),  // eyes
      (0.022, 0.055, 0.080), (-0.044, 0.055, 0.080),  // eyebrows
      (-0.011, 0.035, 0.110), (-0.011, 0.010, 0.118), // nose
      (-0.011, 0.080, 0.090),                        // forehead
      (0.045, 0.020, 0.080), (-0.067, 0.020, 0.080)   // cheeks
    )
    for (x, y, z) <- facePoints do
      withClue(s"face point ($x, $y, $z): ") {
        capCoversFromFront(x, y, z) shouldBe false
        curtains.foreach(c => curtainCoversFromFront(c, x, y, z) shouldBe false)
      }
    // the top of the skull is still covered by the cap
    capCoversFromFront(-0.011, 0.15, 0.0) shouldBe true
    HairStyle.color(Dancer.Leader) should not be HairStyle.color(Dancer.Follower)
  }

  test("loop closure: no blend until the last two counts, then smoothly to the start pose at the loop end") {
    LoopClosure.weight(0.0, 32.0) shouldBe 0.0
    LoopClosure.weight(29.9, 32.0) shouldBe 0.0
    LoopClosure.weight(30.0, 32.0) shouldBe 0.0
    LoopClosure.weight(31.0, 32.0) shouldBe 0.5 +- 1e-9
    LoopClosure.weight(32.0 - 1e-9, 32.0) shouldBe 1.0 +- 1e-6
    LoopClosure.weight(32.0, 32.0) shouldBe 0.0 // wrapped: the start again
    val ws = (0 to 19).map(i => LoopClosure.weight(30.0 + i * 0.1, 32.0))
    ws.sliding(2).foreach(w => w(1) should be >= w(0))
    // a short loop: the blend is at most half the loop
    LoopClosure.weight(0.5, 2.0) shouldBe 0.0
    LoopClosure.weight(2.0 - 1e-9, 2.0) shouldBe 1.0 +- 1e-6
  }

  test("top view: the models are hidden so only the footprints show; the other views show the visible dancers") {
    CameraPreset.showsMannequin(DancerVisibility.Both, Dancer.Leader, topDown = true) shouldBe false
    CameraPreset.showsMannequin(DancerVisibility.Both, Dancer.Follower, topDown = true) shouldBe false
    CameraPreset.showsMannequin(DancerVisibility.Both, Dancer.Leader, topDown = false) shouldBe true
  }
