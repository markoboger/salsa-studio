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

  test("hair: low fade for the leader, long straight hair for the follower down to the shoulder blades") {
    val short = HairStyle.pieces(Dancer.Leader)
    val fades = short.collect { case f: HairPiece.LowFade => f }
    fades should not be empty // low fade, not a helmet, bowl cut or plain crop
    short.exists(_.isInstanceOf[HairPiece.Crop]) shouldBe false
    fades.foreach { f =>
      f.hairlineFront should be < f.hairlineSide  // clean hairline high on the forehead
      f.hairlineSide should be < f.hairlineBack   // sides low above the ears, back down to the nape
      // low fade: the sides reach lower than the temples' hairline of a crop, the fade begins well above the hairline
      f.hairlineSide should be > 1.5
      f.fadeStartSide should be < f.hairlineSide - 0.4
      f.fadeStartBack should be < f.hairlineBack - 0.6
      // colour: full hair colour on top, scalp tone at the lower sides and nape, smooth in between
      HairStyle.fadeAt(f, 0.3, 0.0) shouldBe 0.0
      HairStyle.fadeAt(f, 0.3, math.Pi) shouldBe 0.0
      HairStyle.fadeAt(f, f.hairlineSide, math.Pi / 2) shouldBe 1.0 +- 1e-9
      HairStyle.fadeAt(f, f.hairlineBack, math.Pi) shouldBe 1.0 +- 1e-9
      val mid = HairStyle.fadeAt(f, (f.fadeStartSide + f.hairlineSide) / 2, math.Pi / 2)
      mid should be > 0.3
      mid should be < 0.7
      // fuller top: extra thickness at the crown, none at the sides
      f.topVolume should be > 0.03
      HairStyle.topThicknessAt(f, 0.0) shouldBe f.topVolume +- 1e-9
      HairStyle.topThicknessAt(f, f.hairlineSide) shouldBe 0.0
      // close to the skull, within the head's width
      (f.center.y + f.radii.y * (1 + f.topVolume)) should be > 0.14
      f.radii.x * (1 + f.topVolume) should be < 0.12
    }
    val long = HairStyle.pieces(Dancer.Follower)
    val curtains = long.collect { case c: HairPiece.Curtain => c }
    curtains should not be empty
    curtains.map(_.bottomY).min should be <= -0.30
    long.exists(_.isInstanceOf[HairPiece.LowFade]) shouldBe false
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
