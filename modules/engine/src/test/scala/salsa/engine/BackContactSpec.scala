package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Hands that rest on a partner's back (shoulder blades, back) lie on the partner's torso surface. Since the torsos are
  * oval (Marko, 2026-12-12) the contacts are derived from TorsoShape instead of the old z = -0.15 of the round torso.
  */
class BackContactSpec extends AnyFunSuite with Matchers:
  private def world(d: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(d.placement, v)
  private def hand(d: DancerPose, a: Option[ArmPose]): Vec3 = world(d, a.get.hand)

  /** Distance of a world point from the torso surface of a dancer (0 = on the surface, negative = inside). */
  private def surfaceDistance(dancer: Dancer, pose: DancerPose, p: Vec3): Double = TorsoShape.of(dancer).signedDistance(pose, p)

  test("Closed: the leader's hands rest on the follower's shoulder blades, on her oval torso surface (within 1 mm), and do not sink in") {
    val s = StaticPose.of(Position.Closed)
    for (arm, side) <- List((s.leader.leftArm, Hand.Right), (s.leader.rightArm, Hand.Left)) do
      val h = hand(s.leader, arm) + Vec3(0, HoldSolver.LeaderHandLowering, 0) // the hand is lowered by half an arm thickness
      val d = surfaceDistance(Dancer.Follower, s.follower, h)
      info("Closed leader hand on her " + side + " shoulder blade: surface distance " + "%.1f".format(d * 1000) + " mm, point " + h)
      math.abs(d) should be <= 0.001
      // the contact moved inward from the old round-torso point (z = -0.15 behind her pelvis)
      val old = world(s.follower, s.follower.pelvis + Vec3(side.lateralSign * 0.13, 0.53, -0.15))
      info("  old contact " + old + ", moved by " + "%.1f".format(old.distance(h) * 1000) + " mm")
      old.distance(h) should be > 0.05
  }

  test("HalfOpen: the leader's right hand rests on the follower's left shoulder blade, on her oval torso surface") {
    val s = StaticPose.of(Position.HalfOpen)
    val h = hand(s.leader, s.leader.rightArm) + Vec3(0, HoldSolver.LeaderHandLowering, 0)
    val d = surfaceDistance(Dancer.Follower, s.follower, h)
    info("HalfOpen: surface distance " + "%.1f".format(d * 1000) + " mm")
    math.abs(d) should be <= 0.001
  }

  test("the back and shoulder-blade anchors of both dancers lie on their own torso surface, derived from TorsoShape") {
    val s = StaticPose.of(Position.Closed)
    for (dancer, pose) <- List((Dancer.Leader, s.leader), (Dancer.Follower, s.follower)) do
      for part <- List[BodyPart](BodyPart.Back, BodyPart.ShoulderBlade(Hand.Left), BodyPart.ShoulderBlade(Hand.Right)) do
        val p = BodyAnchors.world(pose, part, false, TorsoShape.of(dancer))
        withClue(dancer.toString + " " + part + ": ") { math.abs(surfaceDistance(dancer, pose, p)) should be <= 0.001 }
        // behind the pelvis
        (Vec3.toLocal(pose.placement, p) - pose.pelvis).z should be < 0.0
    // the old round torso had them at z = -0.15; the oval ones are further in
    BodyAnchors.contactOffset(BodyPart.Back, TorsoShape.Leader).z shouldBe -0.115 +- 1e-9
    BodyAnchors.contactOffset(BodyPart.Back, TorsoShape.Follower).z shouldBe -0.105 +- 1e-9
    BodyAnchors.contactOffset(BodyPart.ShoulderBlade(Hand.Left), TorsoShape.Follower).z shouldBe -0.0452 +- 0.0005
    BodyAnchors.contactOffset(BodyPart.ShoulderBlade(Hand.Left), TorsoShape.Leader).z shouldBe -0.0668 +- 0.0005
  }

  test("Cuddle is not affected: the hip pair meets at (0.33, 1.08, 0.3585) and the joined pair at (0.36, 1.36, 0)") {
    val s = StaticPose.of(Position.Cuddle)
    world(s.leader, s.leader.rightArm.get.hand).distance(Vec3(0.33, 1.08, 0.3585)) should be < 1e-9
    world(s.follower, s.follower.leftArm.get.hand).distance(Vec3(0.33, 1.08, 0.3585)) should be < 1e-9
    world(s.leader, s.leader.leftArm.get.hand).distance(Vec3(0.36, 1.36, 0)) should be < 1e-9
    Position.Cuddle.contacts shouldBe Set.empty[Contact]
  }
