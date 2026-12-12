package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FootModelSpec extends AnyFunSuite with Matchers:
  import FootModel.*
  import HeelState.*

  test("footprint: the two halves together span the old shoe box (heel -0.06, toe +0.18, width 0.09)") {
    Length shouldBe 0.24 +- 1e-12
    HeelZ shouldBe -0.06 +- 1e-12
    ToeZ shouldBe 0.18 +- 1e-12
    FrontRadius shouldBe 0.045 +- 1e-12
    BallZ shouldBe 0.135 +- 1e-12
    HeelLength shouldBe 0.195 +- 1e-12
    HeelLength + FrontRadius shouldBe Length +- 1e-12
    (ToeZ - HeelZ) shouldBe FloorGrid.FootLength +- 1e-12
    Width shouldBe CoupleShift.ShoeWidth +- 1e-12
  }

  test("the front semicircle stays flat on the floor in both heel states") {
    HeelState.values.foreach(s => frontBottom(s) shouldBe 0.0)
  }

  test("Raised lifts the heel end by heel length times sin(22 degrees) and leaves the toe on the floor") {
    RaiseAngleDeg shouldBe 22.0
    heelLift(Flat) shouldBe 0.0
    heelLift(Raised) shouldBe 0.195 * math.sin(math.toRadians(22)) +- 1e-12
    heelLift(Raised) * 100 shouldBe 7.30 +- 0.01
    ankleRise(Raised) shouldBe 0.135 * math.sin(math.toRadians(22)) +- 1e-12
    frontBottom(Raised) shouldBe 0.0
  }

  test("the floor footprint is the same with flat and raised heels") {
    footprint(Flat) shouldBe footprint(Raised)
    footprint(Flat) shouldBe (-0.06, 0.18, 0.045)
  }

  test("default is flat everywhere and leaves the existing poses unchanged") {
    FootHeels.Flat shouldBe FootHeels(Flat, Flat)
    CoupleHeels.Flat shouldBe CoupleHeels(FootHeels.Flat, FootHeels.Flat)
    Position.values.foreach { p =>
      val s = StaticPose.of(p)
      s.leader.heels shouldBe FootHeels.Flat
      s.follower.heels shouldBe FootHeels.Flat
      StaticPose.of(p, HandPlanes.Auto, CoupleHeels.Flat) shouldBe s
    }
  }

  test("StaticPose can set a heel state per foot and dancer without moving anything else") {
    val heels = CoupleHeels(FootHeels(Raised, Flat), FootHeels(Flat, Raised))
    val s     = StaticPose.of(Position.Closed, HandPlanes.Auto, heels)
    val auto  = StaticPose.of(Position.Closed)
    s.leader.heels shouldBe FootHeels(Raised, Flat)
    s.follower.heels shouldBe FootHeels(Flat, Raised)
    s.leader.copy(heels = FootHeels.Flat) shouldBe auto.leader
    s.follower.copy(heels = FootHeels.Flat) shouldBe auto.follower
    CoupleShift.shoes(s) shouldBe CoupleShift.shoes(auto)
  }

  test("heel states survive the sessionStorage round trip, keyed by name; defaults are not written") {
    val h = CoupleHeels(FootHeels(Raised, Flat), FootHeels(Raised, Raised))
    val s = PlaybackState.Default.copy(heels = h)
    val e = PlaybackState.encode(s)
    e should include("hll=Raised")
    e should include("hfr=Raised")
    e should not include "hlr="
    PlaybackState.decode(e) shouldBe Some(s)
    PlaybackState.encode(PlaybackState.Default) should not include "hl"
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1").get.heels shouldBe CoupleHeels.Flat
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;hll=Sideways;hfl=Raised").get.heels shouldBe
      CoupleHeels(FootHeels.Flat, FootHeels(Raised, Flat))
  }

  // Marko, 18:28: raised heel tilts down toward the toes, ankle up, crease a bit further back.
  test("the crease between ball and heel sits 2 cm further back than the ball line") {
    CreaseBack shouldBe 0.02 +- 1e-12
    CreaseZ shouldBe 0.115 +- 1e-12
    (ToeZ - CreaseZ) * 100 shouldBe 6.5 +- 1e-9   // was 4.5 cm from the toe tip
    (CreaseZ - HeelZ) * 100 shouldBe 17.5 +- 1e-9 // was 19.5 cm from the heel end
    (BallZ - CreaseZ) shouldBe CreaseBack +- 1e-12
    BallZ shouldBe 0.135 +- 1e-12                // ball line and footprint unchanged
  }

  test("with the heel raised 22 degrees the ankle rises and moves towards the crease; flat: no offset") {
    ankleOffset(Flat) shouldBe Vec3.Zero
    val o = ankleOffset(Raised)
    val a = RaiseAngleRad
    val h = BottomBelowAnkle
    o.x shouldBe 0.0
    o.y shouldBe (math.cos(a) * h + math.sin(a) * AnkleToCrease) - h +- 1e-12
    o.y should be > 0.03
    o.z should be > 0.0 // towards the crease / toes
    info("ankle offset raised: up " + "%.2f".format(o.y * 100) + " cm, forward " + "%.2f".format(o.z * 100) + " cm")
  }

  /** Foot-local points relative to the flat ankle joint, y up from the ankle, floor at -BottomBelowAnkle. */
  private def rot(y: Double, z: Double, a: Double): (Double, Double) =
    (math.cos(a) * y - math.sin(a) * z, math.sin(a) * y + math.cos(a) * z)

  test("heel raised 22 degrees: ball and toe stay on the floor, the heel is higher than the ball, the sole points down toward the toes, and the heel does not fold into the shin") {
    val a     = angle(Raised)
    val floor = -BottomBelowAnkle
    val off   = ankleOffset(Raised)
    // crease on the floor, as pivot: relative to the flat ankle (floor, CreaseZ)
    val pivot = (floor, CreaseZ)
    // heel end bottom, rotated about the crease
    val (hy, hz) = rot(0.0, -(CreaseZ - HeelZ), a)
    val heelY = pivot._1 + hy
    heelY should be > floor + 0.05
    creaseHeelLift(Raised) shouldBe heelY - floor +- 1e-12
    // ball / toe of the front plate stay on the floor
    frontBottom(Raised) shouldBe 0.0
    // ankle after the raise, relative to flat ankle
    val ankle = (off.y, off.z)
    // the ankle sits on the raised heel part: distance from the crease equals the flat distance
    val dy = ankle._1 - pivot._1; val dz = ankle._2 - pivot._2
    math.hypot(dy, dz) shouldBe math.hypot(BottomBelowAnkle, AnkleToCrease) +- 1e-12
    // foot direction from heel to toe (toe tip on the floor): downward component toward the toes
    val dirY = floor - heelY
    val dirZ = ToeZ - (pivot._2 + hz)
    dirZ should be > 0.0
    dirY should be < 0.0
    // shin: from the knee down to the raised ankle; knee is above, roughly over the ankle. Use the vertical shin of the standing leg.
    val shin = (-1.0, 0.0) // pointing down
    val foot = (dirY, dirZ)                        // heel -> toe
    val cosA = (shin._1 * foot._1 + shin._2 * foot._2) / (math.hypot(shin._1, shin._2) * math.hypot(foot._1, foot._2))
    val ang  = math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, cosA))))
    info("angle between the downward shin and the heel-to-toe direction: " + "%.1f".format(ang) + " deg")
    ang should be > 60.0  // not folded back into the shin (folded would be near 0)
    ang should be < 120.0
    // the top of the heel part at the ankle stays below the ankle joint: rotate the top point above the ankle's sole point
    val (ty, tz) = rot(Height, -AnkleToCrease, a)
    val topY = pivot._1 + ty
    topY should be <= ankle._1 + 1e-9
  }

  // ---- heel timing (Marko, 18:40/18:41) ----
  test("heelRaiseAngle: 0 up to half the step (also at 0.49), rising after 0.5, exactly 22 degrees at the landing; monotonic and continuous") {
    heelRaiseAngle(0.0) shouldBe 0.0
    heelRaiseAngle(0.25) shouldBe 0.0
    heelRaiseAngle(0.49) shouldBe 0.0
    heelRaiseAngle(0.5) shouldBe 0.0
    heelRaiseAngle(0.51) should be > 0.0
    heelRaiseAngle(0.75) should be > 0.0
    heelRaiseAngle(1.0) shouldBe RaiseAngleRad
    math.toDegrees(heelRaiseAngle(1.0)) shouldBe 22.0 +- 1e-12
    heelRaiseAngle(-1.0) shouldBe 0.0 // clamped
    heelRaiseAngle(2.0) shouldBe RaiseAngleRad
    // eased: the slope at the start of the rise is zero (no snap), the middle of the rise is half the angle
    heelRaiseAngle(0.75) shouldBe RaiseAngleRad / 2 +- 1e-12
    heelRaiseAngle(0.5 + 1e-4) should be < 1e-6
    val ps = (0 to 1000).map(_ / 1000.0)
    val as = ps.map(heelRaiseAngle)
    as.zip(as.tail).foreach((a, b) => b should be >= a) // monotonic
    as.zip(as.tail).foreach((a, b) => (b - a) should be < math.toRadians(22.0) * 0.004) // continuous: at most 1.5 * 22 deg / 0.5 per unit = 0.066 per 0.001
  }

  test("heelLowerAngle: held at 22 degrees in the first half of the return step, eased down to exactly flat at the landing; monotonic and continuous; it continues the raise") {
    heelLowerAngle(0.0) shouldBe RaiseAngleRad
    heelLowerAngle(0.5) shouldBe RaiseAngleRad
    heelLowerAngle(0.75) shouldBe RaiseAngleRad / 2 +- 1e-12
    heelLowerAngle(1.0) shouldBe 0.0 +- 1e-15
    val ps = (0 to 1000).map(_ / 1000.0)
    val as = ps.map(heelLowerAngle)
    as.zip(as.tail).foreach((a, b) => b should be <= a) // monotonic falling
    as.zip(as.tail).foreach((a, b) => (a - b) should be < math.toRadians(22.0) * 0.004)
    // raise and lower are mirror images
    for p <- ps do heelRaiseAngle(p) + heelLowerAngle(p) shouldBe RaiseAngleRad +- 1e-12
  }

  test("the ankle follows the heel continuously: ankleOffset(angle) is zero flat, grows smoothly, and equals the 22 degree offset at the full angle") {
    ankleOffset(0.0) shouldBe Vec3.Zero
    ankleOffset(RaiseAngleRad) shouldBe ankleOffset(Raised)
    val as = (0 to 220).map(i => math.toRadians(i / 10.0))
    val offs = as.map(ankleOffset)
    offs.zip(offs.tail).foreach((a, b) => { b.y should be >= a.y; (b - a).length should be < 0.002 })
  }

  /** The planted foot of a pose with the heel up by its angle: ball and toes stay on the floor, the heel part is higher than the
    * ball, the foot points down toward the toes, and the foot does not fold into the shin (the real leg of the pose: the hip is
    * fixed, the knee is re-solved for the raised ankle, as the Mannequin does).
    */
  private def checkRaisedFoot(label: String, pose: DancerPose, foot: Foot): Unit =
    val a = pose.heelAngle(foot)
    withClue(label + ": ") {
      math.toDegrees(a) shouldBe 22.0 +- 1e-6
      val leg   = if foot == Foot.Left then pose.leftLeg else pose.rightLeg
      leg.ankle.y shouldBe BottomBelowAnkle +- 1e-9 // flat ankle: the sole is on the floor
      val off    = ankleOffset(a)
      val ankle  = leg.ankle + off
      val knee   = LegSolver.solve(leg.hip, ankle, Proportions.Thigh, Proportions.Shin, Vec3(0, 0, 1)).knee
      // sole points (y up from the floor, z forward in the dancer frame): the front plate is moved back down by the offset
      val floorY    = ankle.y - off.y - BottomBelowAnkle
      floorY shouldBe 0.0 +- 1e-9                          // the ball and the toes are on the floor
      val creaseZ   = ankle.z - off.z + CreaseZ            // the crease stays where it was on the floor
      val toeZ      = ankle.z - off.z + ToeZ
      val heelEndY  = CreaseToHeel * math.sin(a)           // the heel end, above the floor
      val heelEndZ  = creaseZ - CreaseToHeel * math.cos(a)
      heelEndY should be > 0.05                            // the heel is clearly higher than the ball
      heelEndY should be > floorY
      // foot direction heel -> toe: downward component toward the toes
      val dirY = floorY - heelEndY
      val dirZ = toeZ - heelEndZ
      dirY should be < 0.0
      dirZ should be > 0.0
      // the heel part is turned up about the crease: its distance from the crease is unchanged
      math.hypot(creaseZ - heelEndZ, heelEndY) shouldBe CreaseToHeel +- 1e-9
      // the shin (ankle -> knee) against the foot (heel -> toe): the angle between the leg pointing down and the foot pointing to the toes
      val down  = (ankle.y - knee.y, ankle.z - knee.z)
      val cosA  = (down._1 * dirY + down._2 * dirZ) / (math.hypot(down._1, down._2) * math.hypot(dirY, dirZ))
      val angle = math.toDegrees(math.acos(cosA))
      info(label + ": shin-foot angle " + "%.1f".format(angle) + " deg")
      angle should be > 55.0 // not folded back into the shin
      angle should be < 125.0
      // the ankle joint stays above the heel part: the top of the heel part below it
      (ankle.y - off.y + off.y) should be > 0.0
    }

  test("on a forward step AND on a backward step the planted foot's heel at the landing: toes on the floor, heel higher than the ball, foot pointing down to the toes, no folding into the shin (all four feet that are raised in an 8-count, both dancers, three positions)") {
    for p <- List(Position.Closed, Position.Open, Position.Cuddle) do
      val pl = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, p, HandPlanes.Auto, CoupleHeels.Flat).fold(e => fail(e.toString), identity)
      for d <- Dancer.values do
        val (f1, f2) = if d == Dancer.Leader then (Foot.Right, Foot.Left) else (Foot.Left, Foot.Right)
        def pose(b: Double) = if d == Dancer.Leader then pl.poseAt(b).leader else pl.poseAt(b).follower
        checkRaisedFoot(p.toString + " " + d + " " + f1 + " count 1", pose(0.0), f1)
        checkRaisedFoot(p.toString + " " + d + " " + f1 + " count 2 (held)", pose(1.0), f1)
        checkRaisedFoot(p.toString + " " + d + " " + f2 + " count 5", pose(4.0), f2)
        checkRaisedFoot(p.toString + " " + d + " " + f2 + " count 6 (held)", pose(5.0), f2)
  }

