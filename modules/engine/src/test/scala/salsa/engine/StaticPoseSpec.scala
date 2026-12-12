package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class StaticPoseSpec extends AnyFunSuite with Matchers:

  test("every position gives each dancer exactly the position's placement") {
    Position.values.foreach { p =>
      val s = StaticPose.of(p)
      s.position shouldBe p
      s.leader.placement shouldBe p.placement(Dancer.Leader).copy(anchor = p.placement(Dancer.Leader).anchor + CoupleShift.offset(p))
      s.follower.placement shouldBe p.placement(Dancer.Follower).copy(anchor = p.placement(Dancer.Follower).anchor + CoupleShift.offset(p))
      s.dancer(Dancer.Leader) shouldBe s.leader
      StaticPose.of(p, Dancer.Follower) shouldBe s.follower
    }
  }

  test("leader and follower stand differently in every position") {
    Position.values.foreach { p =>
      val s = StaticPose.of(p)
      s.leader.placement should not be s.follower.placement
      s.leader.placement.anchor should not be s.follower.placement.anchor
    }
  }

  test("the pose is neutral: standing straight over the anchor with the feet together and no arms") {
    Position.values.foreach { p =>
      val d = StaticPose.of(p, Dancer.Leader)
      d.pelvis.x shouldBe p.torsoShift(Dancer.Leader) +- 1e-9
      d.pelvis.z shouldBe 0.0 +- 1e-9
      d.pelvis.y shouldBe Proportions.PelvisHeight +- 1e-9
      d.leftLeg.ankle.y shouldBe Proportions.AnkleHeight +- 1e-9
      d.rightLeg.ankle.y shouldBe Proportions.AnkleHeight +- 1e-9
      d.leftLeg.ankle.x shouldBe Timeline.HalfStance + p.footOffset(Dancer.Leader).x +- 1e-9
      d.rightLeg.ankle.x shouldBe -Timeline.HalfStance + p.footOffset(Dancer.Leader).x +- 1e-9
    }
  }

  test("held hands get arm poses in the static pose, free hands do not") {
    // LeftRight only (no position has a single hold any more: the Shadow positions hold both same-side pairs)
    val base = StaticPose.of(Position.ShadowLeader)
    val arms = HoldSolver.solve(Holds.of(HandHold.LeftRight), FollowerRule.Parallel, base.leader, base.follower)
    arms.leader.left should not be None
    arms.leader.right shouldBe None
    arms.follower.right should not be None
    arms.follower.left shouldBe None
  }

  test("the function is pure: the same position gives the same scene") {
    Position.values.foreach(p => StaticPose.of(p) shouldBe StaticPose.of(p))
  }
