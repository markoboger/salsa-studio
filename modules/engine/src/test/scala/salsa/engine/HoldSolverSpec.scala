package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class HoldSolverSpec extends AnyFunSuite with Matchers:
  import TestPoses.*

  private val slots = Seq(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private val Mirror = FollowerRule.Mirror

  /** Two dancers facing each other, gap metres apart (centre to centre). */
  private def facing(gap: Double) = (pose(Vec2(-gap / 2, 0), East), pose(Vec2(gap / 2, 0), West))

  private def handWorld(p: DancerPose, a: ArmPose): Vec3 = Vec3.toWorld(p.placement, a.hand)

  test("two hands meet half way between equal arms, below shoulder height") {
    val m = HoldSolver.meetingPoint(Vec3(-0.2, 1.5, 0), Vec3(0.2, 1.5, 0), 0.63, 0.63)
    m.reachable shouldBe true
    m.point.x shouldBe 0.0 +- 1e-9
    m.point.z shouldBe 0.0 +- 1e-9
    m.point.y should be < 1.5
    m.point.y should be >= 1.5 - HoldSolver.HoldDrop - 1e-9
  }

  test("the meeting point is within comfortable reach of both shoulders") {
    val a = Vec3(-0.4, 1.5, 0)
    val b = Vec3(0.4, 1.5, 0.1)
    val m = HoldSolver.meetingPoint(a, b, 0.63, 0.63)
    m.reachable shouldBe true
    m.point.distance(a) should be <= 0.63 * HoldSolver.Comfort + 1e-9
    m.point.distance(b) should be <= 0.63 * HoldSolver.Comfort + 1e-9
  }

  test("with unequal reaches the meeting point is shifted towards the shorter arm") {
    val m = HoldSolver.meetingPoint(Vec3(0, 1.5, 0), Vec3(1.0, 1.5, 0), 0.4, 0.6, drop = 0)
    m.point.x shouldBe 0.4 +- 1e-9
  }

  test("shoulders further apart than both arms together cannot meet") {
    val m = HoldSolver.meetingPoint(Vec3(-1, 1.5, 0), Vec3(1, 1.5, 0), 0.63, 0.63)
    m.reachable shouldBe false
    m.point.x shouldBe 0.0 +- 1e-9
  }

  test("Closed embrace solved at a close stance: all four arms reach exactly their targets") {
    val (l, f) = facing(0.3)
    val arms   = HoldSolver.solve(Position.Closed.defaults, Mirror, l, f, highArms = true)
    List(arms.leader.left, arms.leader.right, arms.follower.left, arms.follower.right)
      .foreach(_.map(_.status) shouldBe Some(IKStatus.Reached))
    // leader's hands on the follower's shoulder blades
    handWorld(l, arms.leader.left.get).distance(BodyAnchors.world(f, BodyPart.ShoulderBlade(Hand.Right), true, TorsoShape.Follower) - Vec3(0, HoldSolver.LeaderHandLowering, 0)) should be < 1e-9
    handWorld(l, arms.leader.right.get).distance(BodyAnchors.world(f, BodyPart.ShoulderBlade(Hand.Left), true, TorsoShape.Follower) - Vec3(0, HoldSolver.LeaderHandLowering, 0)) should be < 1e-9
    // follower's hands on the leader's shoulders, a little above them
    val up = Vec3(0, BodyAnchors.FollowerHandAboveShoulder, 0)
    handWorld(f, arms.follower.left.get).distance(BodyAnchors.world(l, BodyPart.Shoulder(Hand.Right)) + up) should be < 1e-9
    handWorld(f, arms.follower.right.get).distance(BodyAnchors.world(l, BodyPart.Shoulder(Hand.Left)) + up) should be < 1e-9
  }

  test("a free hand has no arm pose") {
    val (l, f) = facing(0.4)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.RightLeft)), Mirror, l, f)
    arms.leader.left shouldBe None
    arms.leader.right should not be None
    arms.follower.left should not be None
    arms.follower.right shouldBe None
    HoldSolver.solve(Holds.Empty, Mirror, l, f) shouldBe HoldArms(ArmPair.Free, ArmPair.Free)
  }

  test("BothHands uses all four arms, two meeting points") {
    val (l, f) = facing(0.4)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.BothHands)), Mirror, l, f)
    handWorld(l, arms.leader.left.get).distance(handWorld(f, arms.follower.right.get)) should be < 1e-9
    handWorld(l, arms.leader.right.get).distance(handWorld(f, arms.follower.left.get)) should be < 1e-9
    handWorld(l, arms.leader.left.get).distance(handWorld(l, arms.leader.right.get)) should be > 0.1
  }

  test("arm poses are dancer-local: shoulders sit at the dancer's shoulder joints") {
    val (l, f) = facing(0.4)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.BothHands)), Mirror, l, f)
    arms.leader.left.get.shoulder shouldBe BodyAnchors.shoulderLocal(l, Hand.Left)
    arms.follower.right.get.shoulder shouldBe BodyAnchors.shoulderLocal(f, Hand.Right)
  }

  test("every contact point can be reached from a close stance") {
    val (l, f) = facing(0.4)
    val contacts = List(
      L.right on F.back, L.right on F.rightShoulder, L.left on F.leftShoulder,
      L.right on F.leftWaist, L.left on F.rightWaist
    )
    contacts.foreach { c =>
      val arm = HoldSolver.solve(Holds(contacts = Set(c)), Mirror, l, f).leader(c.hand.hand).get
      withClue(c.toString + ": ") { arm.status shouldBe IKStatus.Reached }
    }
  }

  test("a hand behind the head bends the elbow up and out") {
    val (l, f) = facing(0.4)
    val arm    = HoldSolver.solve(Holds(contacts = Set(L.right on F.behindHead)), Mirror, l, f).leader.right.get
    arm.elbow.y should be > arm.shoulder.y - 0.05
    arm.elbow.x should be < arm.shoulder.x // right side: out is towards -x in dancer-local coordinates
  }

  test("at crossed arms the over hand is held higher than the under hand") {
    val (l, f) = facing(0.5)
    val holds  = Holds(Set(HandHold.RightRight, HandHold.LeftLeft), Set.empty, Some(ArmOrder.RightOver))
    val arms   = HoldSolver.solve(holds, Mirror, l, f)
    val over   = handWorld(l, arms.leader.right.get)
    val under  = handWorld(l, arms.leader.left.get)
    (over.y - under.y) shouldBe (2 * HoldSolver.LayerLift) +- 1e-6
    handWorld(f, arms.follower.right.get).distance(over) should be < 1e-9
    handWorld(f, arms.follower.left.get).distance(under) should be < 1e-9
  }

  test("a crossed hold lifts the arm it puts on top") {
    val (l, f) = facing(0.5)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.CrossHandsLeftUp)), Mirror, l, f)
    handWorld(l, arms.leader.left.get).y should be > handWorld(l, arms.leader.right.get).y
  }

  test("uncrossed arms are not lifted or lowered") {
    val (l, f) = facing(0.5)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.BothHands)), Mirror, l, f)
    handWorld(l, arms.leader.left.get).y shouldBe handWorld(l, arms.leader.right.get).y +- 1e-9
  }

  test("dancers too far apart: the arms are clamped and reported as too far") {
    val (l, f) = facing(1.6)
    val arms   = HoldSolver.solve(Holds(Set(HandHold.LeftRight)), Mirror, l, f)
    val la     = arms.leader.left.get
    la.status shouldBe IKStatus.TooFar
    la.reachable shouldBe false
    la.shoulder.distance(la.hand) shouldBe ArmProportions.Reach +- 1e-9
    arms.follower.right.get.status shouldBe IKStatus.TooFar
  }

  test("a contact that is out of reach is reported") {
    val (l, f) = facing(1.2)
    HoldSolver.solve(Holds(contacts = Set(L.right on F.back)), Mirror, l, f).leader.right.get.status shouldBe IKStatus.TooFar
  }

  test("the timeline player exposes the arms of the held hands in the pose") {
    val tl     = Timeline.compileOrThrow(figure("closed", Position.Closed)(slots*))
    val player = TimelinePlayer(tl)
    (0 until 8).foreach { beat =>
      val s = player.poseAt(beat)
      s.leader.leftArm should not be None
      s.leader.rightArm should not be None
      s.follower.leftArm should not be None
      s.follower.rightArm should not be None
    }
  }

  test("only the hands in the position's holds get an arm pose") {
    val tl = Timeline.compileOrThrow(figure("shadow", Position.ShadowLeader, HandHold.LeftRight)(slots*))
    val s  = TimelinePlayer(tl).poseAt(2)
    s.leader.leftArm should not be None
    s.leader.rightArm shouldBe None
    s.follower.rightArm should not be None
    s.follower.leftArm shouldBe None
  }

  test("dancers standing too far apart report hands that cannot meet") {
    val (l, f) = facing(1.5)
    val arms   = HoldSolver.solve(Holds.of(HandHold.LeftRight), Mirror, l, f)
    arms.leader.left.get.status shouldBe IKStatus.TooFar
    arms.follower.right.get.status shouldBe IKStatus.TooFar
  }

  test("every position solves to finite arm poses") {
    Position.values.foreach { p =>
      val s = TimelinePlayer(Timeline.compileOrThrow(figure("p " + p, p)(slots*))).poseAt(1.5)
      List(s.leader.leftArm, s.leader.rightArm, s.follower.leftArm, s.follower.rightArm).flatten.foreach { a =>
        List(a.elbow, a.wrist, a.hand).foreach(v => List(v.x, v.y, v.z).foreach(c => withClue(p.toString)(c.isNaN shouldBe false)))
      }
    }
  }

  test("a figure without holds keeps the plain body pose") {
    val player = TimelinePlayer(Timeline.compileOrThrow(figure("loose", Position.Open)(slots*).holding()))
    val s      = player.poseAt(1.5)
    s.leader.leftArm shouldBe None
    s.leader.rightArm shouldBe None
    s.leader.copy(heels = FootHeels.Flat, heelAngles = None) shouldBe SimpleBodySolver().solve(player.footPoseAt(1.5, Dancer.Leader).copy(stillTorso = true)) // the dance holds the torso still (the heels are the heel plan's: a raised heel is held at beat 1.5)
  }
