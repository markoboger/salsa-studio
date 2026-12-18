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

  test("hair: short hair for the leader, long straight hair for the follower down to the shoulder blades") {
    val short = HairStyle.pieces(Dancer.Leader)
    val crops = short.collect { case c: HairPiece.Crop => c }
    crops should not be empty // close-fitting tapered crop shell, not a helmet or bowl cut
    crops.foreach { c =>
      c.hairlineFront should be < c.hairlineSide  // hairline high on the forehead
      c.hairlineSide should be < c.hairlineBack   // sides taper above the ears, back down to the nape
    }
    val long = HairStyle.pieces(Dancer.Follower)
    val curtains = long.collect { case c: HairPiece.Curtain => c }
    curtains should not be empty
    curtains.map(_.bottomY).min should be <= -0.30
    // the hair stays on the skull: top of the cap above the head joint, within the head's width
    val caps = long.collect { case e: HairPiece.Ellipsoid => e } ++ short.collect { case e: HairPiece.Ellipsoid => e } ++ short.collect { case sh: HairPiece.Shell => HairPiece.Ellipsoid(sh.center, sh.radii) } ++ short.collect { case c: HairPiece.Crop => HairPiece.Ellipsoid(c.center, c.radii) }
    caps.collect { case e: HairPiece.Ellipsoid => e }.foreach { e =>
      (e.center.y + e.radii.y) should be > 0.14
      e.radii.x should be < 0.12
    }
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
