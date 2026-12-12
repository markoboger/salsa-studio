package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Koordination in the engine: the feet do not move, the weight moves, and HipMotion turns every weight transfer into the
  * hip swing (sideways shift and rotation towards the weighted foot); forward/back stays zero in place.
  */
class KoordinationHipSpec extends AnyFunSuite with Matchers:
  private val timeline = Timeline.compileOrThrow(Koordination.figure(Position.Closed))
  private val player   = TimelinePlayer(timeline)
  private val solver   = SimpleBodySolver()
  private val leaderWeight = Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)
  private def weightOf(d: Dancer, k: Int): Foot = if d == Dancer.Leader then leaderWeight(k) else leaderWeight(k).other
  private def dancing(beat: Double, d: Dancer) = solver.solve(player.footPoseAt(beat, d).copy(stillTorso = true))
  private val fine = (0 to 8 * 40).map(_ / 40.0) // every 1/40 beat over one 8-count

  /** Left is +x in dancer-local space: weight on L shifts the hips to +x. */
  private def towards(f: Foot): Double = f.lateralSign

  test("the feet never move, not even between counts: every foot of both dancers is constant over the whole 8-count") {
    for d <- Dancer.values; b <- fine do
      val fp = player.footPoseAt(b, d); val f0 = player.footPoseAt(0, d)
      withClue(s"$d beat $b") {
        fp.left shouldBe f0.left
        fp.right shouldBe f0.right
        fp.left.y shouldBe 0.0
        fp.right.y shouldBe 0.0
        fp.placement shouldBe f0.placement
      }
  }

  test("on every count the hips are 3.5 cm to the side and turned 8 degrees, towards the weighted foot; nothing forward/back or down") {
    for d <- Dancer.values; k <- 0 until 8 do
      val pose = dancing(k, d); val w = weightOf(d, k)
      withClue(s"$d count ${k + 1} weight $w") {
        pose.hipShift.x shouldBe towards(w) * HipMotion.LateralShift +- 1e-9
        pose.hipYaw shouldBe towards(w) * HipMotion.RotationRad +- 1e-9
        pose.hipShift.z shouldBe 0.0 +- 1e-12
        pose.hipShift.y shouldBe 0.0 +- 1e-12
        math.signum(pose.hipShift.x) shouldBe towards(w)
        math.signum(pose.hipYaw) shouldBe towards(w)
      }
  }

  test("over the whole 8-count the sideways shift stays within 3.5 cm and the rotation within 8 degrees, and forward/back stays zero") {
    for d <- Dancer.values; b <- fine do
      val p = dancing(b, d)
      withClue(s"$d beat $b") {
        math.abs(p.hipShift.x) should be <= HipMotion.LateralShift + 1e-9
        math.abs(math.toDegrees(p.hipYaw)) should be <= 8.0 + 1e-9
        p.hipShift.z shouldBe 0.0 +- 1e-12
        // belly and shoulders follow only the forward/back part: in place they do not move at all
        p.pelvis shouldBe dancing(0, d).pelvis
      }
  }

  test("the weight changes on counts 1 2 3 and 5 6 7 and not on 4 and 8: the hips swing there and hold on the pauses") {
    for d <- Dancer.values do
      // the weight moves on the way into counts 2, 3, 5, 6, 7 and (the loop) 1: half way the hips are clearly between
      for k <- Seq(0, 1, 3, 4, 5, 7) do
        val a = dancing(k, d); val b = dancing(k + 0.5, d); val c = dancing(k + 1, d)
        withClue(s"$d count ${k + 1}->${k + 2}") { math.abs(b.hipShift.x) should be < math.abs(a.hipShift.x) - 1e-9; c.hipShift.x shouldBe -a.hipShift.x +- 1e-9 }
      // pauses: no weight change onto 4 (beat 2 -> 3) and onto 8 (beat 6 -> 7): the hips stand still
      for (from, to) <- Seq(2 -> 3, 6 -> 7) do
        for b <- (0 to 20).map(i => from + i / 20.0) do
          withClue(s"$d beat $b") {
            dancing(b, d).hipShift.x shouldBe dancing(from, d).hipShift.x +- 1e-12
            dancing(b, d).hipYaw shouldBe dancing(from, d).hipYaw +- 1e-12
          }
  }

  private def flat(p: DancerPose): Vector[Double] =
    def v(x: Vec3) = Vector(x.x, x.y, x.z)
    v(p.pelvis) ++ v(p.hipShift) ++ Vector(p.hipYaw, p.weightOnRight) ++
      Vector(p.leftLeg, p.rightLeg).flatMap(l => v(l.hip) ++ v(l.knee) ++ v(l.ankle))

  test("the loop closes: the pose at beat 8 equals the pose at beat 0 (both dancers) and is continuous across the loop restart") {
    for d <- Dancer.values do
      val p0 = player.poseAt(0); val p8 = player.poseAt(8)
      val (a, b) = if d == Dancer.Leader then (p0.leader, p8.leader) else (p0.follower, p8.follower)
      flat(a).zip(flat(b)).foreach((x, y) => x shouldBe y +- 1e-9)
      // continuity: just before and just after the restart the pose is (almost) the same, and 1 beat earlier/later is not a jump
      val eps    = 1e-6
      val before = flat(if d == Dancer.Leader then player.poseAt(8 - eps).leader else player.poseAt(8 - eps).follower)
      val after  = flat(if d == Dancer.Leader then player.poseAt(8 + eps).leader else player.poseAt(8 + eps).follower)
      flat(a).zip(before).foreach((x, y) => x shouldBe y +- 1e-4)
      flat(a).zip(after).foreach((x, y) => x shouldBe y +- 1e-4)
      // the whole 8-count repeats: beat b and beat b + 8 are the same pose
      for b <- fine do
        flat(dancing(b, d)).zip(flat(dancing(b + 8, d))).foreach((x, y) => x shouldBe y +- 1e-9)
  }

  test("the beat before the loop restart (count 8 to count 1) swings the hips like any other transfer: R to L") {
    for d <- Dancer.values do
      val end = dancing(7, d); val start = dancing(8, d)
      end.hipShift.x shouldBe towards(weightOf(d, 7)) * HipMotion.LateralShift +- 1e-9
      start.hipShift.x shouldBe towards(weightOf(d, 0)) * HipMotion.LateralShift +- 1e-9
      math.signum(end.hipShift.x) should not be math.signum(start.hipShift.x)
  }
