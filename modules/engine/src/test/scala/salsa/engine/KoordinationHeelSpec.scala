package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Koordination heels (Marko, 18:52): on the shifting counts the unweighted foot lifts its heel (ball on the floor, knee
  * bends), the weighted foot stays flat; on the pauses 4 and 8 both feet are flat. */
class KoordinationHeelSpec extends AnyFunSuite with Matchers:
  private val timeline = Timeline.compileOrThrow(Koordination.figure(Position.Closed))
  private def fp(d: DancerFrame, w: Double) = FootPose(d.placement, Vec3.floor(d.left), Vec3.floor(d.right), w)
  private val player = TimelinePlayer(timeline, leadIn = Some(LeadIn(fp(timeline.frame(7).leader, 1.0), fp(timeline.frame(7).follower, 0.0))))
  private val full   = FootModel.RaiseAngleDeg
  private def pose(b: Double, d: Dancer): DancerPose = if d == Dancer.Leader then player.poseAt(b).leader else player.poseAt(b).follower
  private def deg(b: Double, d: Dancer, f: Foot): Double = math.toDegrees(pose(b, d).heelAngle(f))

  /** Leader weight on counts 1..8. */
  private val leaderWeight = Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)
  private def weightOf(d: Dancer, k: Int) = if d == Dancer.Leader then leaderWeight(k) else leaderWeight(k).other
  private val shifting = Seq(0, 1, 2, 4, 5, 6)
  private val pauses   = Seq(3, 7)

  test("on the shifting counts 1 2 3 5 6 7 the unweighted foot's heel is fully raised (22 degrees) and the weighted foot is flat, both dancers") {
    for d <- Dancer.values; k <- shifting; f <- Foot.values do
      val expected = if f == weightOf(d, k) then 0.0 else full
      withClue(s"$d count ${k + 1} $f weight ${weightOf(d, k)}") { deg(k, d, f) shouldBe expected +- 1e-9 }
  }

  // Changed 2026-12-12 19:41 (Marko): on the pauses 4 and 8 the free (unweighted) foot stays raised, heel up, ball on the
  // floor; only the weighted foot is flat. Before, both feet were flat on 4 and 8.
  test("on the pauses 4 and 8 the free foot stays raised (22 degrees) and the weighted foot is flat, both dancers") {
    for d <- Dancer.values; k <- pauses; f <- Foot.values do
      val expected = if f == weightOf(d, k) then 0.0 else full
      withClue(s"$d count ${k + 1} $f weight ${weightOf(d, k)}") { deg(k, d, f) shouldBe expected +- 1e-9 }
  }

  test("the heel state shown is Raised exactly where the heel is up") {
    for d <- Dancer.values; k <- 0 until 8; f <- Foot.values do
      val p = pose(k, d)
      p.heels(f) shouldBe (if p.heelAngle(f) > 0.0 then HeelState.Raised else HeelState.Flat)
  }

  test("the ball stays on the floor: a raised heel moves the ankle up (about the crease), never below the floor") {
    FootModel.ankleOffset(FootModel.RaiseAngleRad).y should be > 0.0
    FootModel.ankleOffset(0.0) shouldBe Vec3.Zero
  }

  /** Knee flexion (degrees away from a straight leg) as drawn: the raised heel moves the ankle (FootModel.ankleOffset), the
    * knee is re-solved with the hip fixed (as Mannequin does). */
  private def kneeFlexion(b: Double, d: Dancer, f: Foot): Double =
    val p    = pose(b, d)
    val leg  = if f == Foot.Left then p.leftLeg else p.rightLeg
    val a    = leg.ankle + FootModel.ankleOffset(p.heelAngle(f))
    val knee = if a == leg.ankle then leg.knee else LegSolver.solve(leg.hip, a, Proportions.Thigh, Proportions.Shin, Vec3(0, 0, 1)).knee
    val u = (leg.hip - knee).normalized; val v = (a - knee).normalized
    180.0 - math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, u.dot(v)))))

  test("the knee of the raised foot bends more than when the foot is flat") {
    for d <- Dancer.values; k <- shifting do
      val free = weightOf(d, k).other
      val flat = weightOf(d, k)
      withClue(s"$d count ${k + 1}") { kneeFlexion(k, d, free) should be > kneeFlexion(k, d, flat) + 0.5 }
  }

  test("heel rise and lowering are smooth within each count: no jump, monotonic between the landed states") {
    for d <- Dancer.values; f <- Foot.values; k <- 0 until 8 do
      val samples = (0 to 100).map(i => deg(k + i / 100.0, d, f))
      val dir = math.signum(samples.last - samples.head)
      for i <- 1 until samples.size do
        withClue(s"$d $f count ${k + 1} sample $i") {
          math.abs(samples(i) - samples(i - 1)) should be < 1.0
          (samples(i) - samples(i - 1)) * dir should be >= -1e-9
        }
  }

  test("the loop closes: heels at beat 8 equal heels at beat 0 (flat) and are continuous across the restart; beat b and b + 8 agree") {
    for d <- Dancer.values; f <- Foot.values do
      // beat 0 and beat 8 are both count 1 (landed): the unweighted heel is up there, on the pause count 8 (beat 7) the free foot is raised
      deg(8, d, f) shouldBe deg(0, d, f) +- 1e-9
      deg(7, d, f) shouldBe (if f == weightOf(d, 7) then 0.0 else full) +- 1e-9 // pause 8: free foot raised (Marko, 19:41)
      deg(8 - 1e-6, d, f) shouldBe deg(8, d, f) +- 1e-3
      deg(-1e-6, d, f) shouldBe deg(0, d, f) +- 1e-3
      for i <- 0 to 160 do deg(i / 20.0, d, f) shouldBe deg(i / 20.0 + 8, d, f) +- 1e-9
  }

  test("the lead-in from the closed stance starts flat and rises smoothly into count 1 (leader: R unweighted)") {
    for d <- Dancer.values; f <- Foot.values do deg(-1.0, d, f) shouldBe 0.0 +- 1e-9
    deg(-0.5, Dancer.Leader, Foot.Right) should be > 0.0
    deg(-0.5, Dancer.Leader, Foot.Right) should be < full
    deg(-0.5, Dancer.Leader, Foot.Left) shouldBe 0.0 +- 1e-9
  }

  test("the hip swing is unchanged: 3.5 cm to the side and 8 degrees towards the weighted foot, nothing forward/back") {
    for d <- Dancer.values; k <- 0 until 8 do
      val p = pose(k, d); val s = weightOf(d, k).lateralSign
      p.hipShift.x shouldBe s * HipMotion.LateralShift +- 1e-9
      p.hipYaw shouldBe s * HipMotion.RotationRad +- 1e-9
      p.hipShift.z shouldBe 0.0 +- 1e-12
  }

  test("other figures keep their own heel plan: the BasicStep is not treated as Koordination") {
    val basic = Timeline.compileOrThrow(BasicStep.figure(Position.Closed))
    KoordinationHeels.appliesTo(basic) shouldBe false
    KoordinationHeels.appliesTo(timeline) shouldBe true
    val bp = TimelinePlayer(basic)
    for k <- 0 until 8; d <- Dancer.values; f <- Foot.values do
      bp.heelAnglesAt(k + 0.3, d)(f) shouldBe math.max(0.0, bp.heelPlan.angle(k + 0.3, d, f)) +- 1e-12
  }
