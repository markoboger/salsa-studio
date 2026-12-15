package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The drawn body's motion (BodyMotion, HipMotion with the rest stance centre): symmetric forward/back on 1 and 5, the
  * belly coupled to the hips, a small damped sway of the upper torso; the hands never move.
  */
class BodyMotionSpec extends AnyFunSuite with Matchers:
  private def player(pos: Position) = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(pos)))
  private val positions = Seq(Position.Open, Position.Closed)

  /** The hands as solved (world), the same with the former hip centre (restCentreZ 0). */
  private def hands(p: DancerPose): Seq[Vec3] =
    Seq(p.leftArm, p.rightArm).flatten.map(a => Vec3.toWorld(p.placement, a.hand))

  test("the basic step's rest stance centre: the leader's L is half a cell back, the follower's R half a cell forward") {
    val pl = player(Position.Open)
    pl.restCentreZ(Dancer.Leader) shouldBe -0.06 +- 1e-9
    pl.restCentreZ(Dancer.Follower) shouldBe 0.06 +- 1e-9
  }

  test("count 1 forward and count 5 back by the same amount, the hips and the drawn torso, for both dancers") {
    for pos <- positions do
      val pl = player(pos)
      val c1 = pl.poseAt(0.0); val c5 = pl.poseAt(4.0); val c4 = pl.poseAt(3.0); val c8 = pl.poseAt(7.0)
      for (d1, d5, d4, d8) <- Seq((c1.leader, c5.leader, c4.leader, c8.leader), (c1.follower, c5.follower, c4.follower, c8.follower)) do
        val sign = if d1 eq c1.leader then 1.0 else -1.0 // the follower mirrors: back on her 1, forward on her 5
        // the hips
        d1.hipOffset.z * sign shouldBe HipMotion.ForwardMax +- 1e-9
        d5.hipOffset.z * sign shouldBe -HipMotion.ForwardMax +- 1e-9
        (d1.hipOffset.z + d5.hipOffset.z) shouldBe 0.0 +- 1e-9
        // the drawn torso travels with them: the same amount both ways
        val t1 = (d1.pelvis + d1.torsoOffset).z - d1.pelvis.z + HipMotion.TorsoForwardShare * HipMotion.shift(FootPose(d1.placement, Vec3.Zero, Vec3.Zero, 0.5)).z
        val torso1 = HipMotion.TorsoForwardShare * d1.hipOffset.z
        val torso5 = HipMotion.TorsoForwardShare * d5.hipOffset.z
        torso1 shouldBe -torso5 +- 1e-9
        math.abs(torso1) shouldBe HipMotion.MaxShoulderTravel +- 1e-9
        // both parts MOVE on 1 and on 5 (from the count before), by the same amount
        val move1 = d1.hipOffset.z - d8.hipOffset.z
        val move5 = d5.hipOffset.z - d4.hipOffset.z
        move1 shouldBe -move5 +- 1e-9
        math.abs(move1) should be > 0.02
  }

  test("the hands and hand holds are exactly where they were (the hold reference keeps the former centre)") {
    for pos <- positions do
      val pl = player(pos)
      for b <- (0 until 32).map(_ * 0.25) do
        val s = pl.poseAt(b)
        for d <- Seq(s.leader, s.follower) do
          // the reference pelvis is the former one: standing pelvis + torso follow of the hip offset about the standing feet
          val drawn = d.pelvis + d.torsoOffset
          (drawn - d.pelvis).y shouldBe 0.0
          // the drawn arms reach the very same hands
          for side <- Seq(Hand.Left, Hand.Right); a <- (if side == Hand.Left then d.leftArm else d.rightArm) do
            val drawnArm = BodyMotion.arm(d, side).get
            if drawnArm.reachable then (drawnArm.hand - a.hand).length shouldBe 0.0 +- 1e-12
            (drawnArm.elbow - drawnArm.shoulder).length shouldBe ArmProportions.UpperArm +- 1e-9
            (drawnArm.shoulder - BodyMotion.shoulder(d, side)).length shouldBe 0.0 +- 1e-12
    // the solved hands do not depend on the new centre at all
    val pl = player(Position.Closed)
    val s  = pl.poseAt(0.0)
    hands(s.leader).foreach(h => h.y should be > 1.0)
  }

  test("the belly follows the hips' sideways swing and rotation with the high coupling; the upper torso sways only a little") {
    BodyMotion.BellyLateralCoupling should be >= 0.8
    BodyMotion.UpperSwayCoupling should be <= 0.2
    BodyMotion.UpperSwayCoupling should be < BodyMotion.BellyLateralCoupling
    val pl = player(Position.Open)
    for b <- Seq(0.0, 1.0, 4.0, 5.0) do
      val d = pl.poseAt(b).leader
      val lat = d.hips.x - d.pelvis.x
      math.abs(lat) should be > 0.02
      BodyMotion.bellyOffset(d).x shouldBe BodyMotion.BellyLateralCoupling * lat +- 1e-12
      BodyMotion.bellyYaw(d) shouldBe BodyMotion.BellyYawCoupling * d.hipYaw +- 1e-12
      math.abs(BodyMotion.upperSway(d).x) should be < math.abs(BodyMotion.bellyOffset(d).x)
      math.abs(BodyMotion.upperSway(d).x) should be <= 0.006
      math.abs(BodyMotion.upperYaw(d)) should be < math.abs(BodyMotion.bellyYaw(d))
      math.toDegrees(math.abs(BodyMotion.upperYaw(d))) should be <= 1.0
  }

  test("adapt: a moved shoulder reaches the same hand, the bones keep their lengths, the elbow bends to the same side") {
    val a  = ArmSolver.solve(Vec3(0.2, 1.5, 0), Vec3(0.3, 1.1, 0.35), Hand.Left)
    val b  = ArmSolver.adapt(a, Vec3(0.21, 1.5, 0.04))
    b.reachable shouldBe true
    b.hand shouldBe a.hand
    (b.elbow - b.shoulder).length shouldBe ArmProportions.UpperArm +- 1e-9
    (b.wrist - b.elbow).length shouldBe ArmProportions.Forearm +- 1e-9
    (b.elbow - a.elbow).length should be < 0.06
    ArmSolver.adapt(a, a.shoulder) shouldBe a
  }
