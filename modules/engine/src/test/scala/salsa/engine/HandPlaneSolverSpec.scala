package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class HandPlaneSolverSpec extends AnyFunSuite with Matchers:
  private val Planes   = HandPlane.values.toList
  private val Sample   = List(Position.Closed, Position.HalfOpen, Position.Open, Position.SieteFollower)
  private val Hold     = List(Position.HalfOpen, Position.SieteFollower,
    Position.Cuddle, Position.Sweetheart, Position.ShadowFollower, Position.Open)

  private def planes(h: Hand, p: HandPlane): HandPlanes = HandPlanes.Auto.updated(h, Some(p))
  private def arm(d: DancerPose, h: Hand): Option[ArmPose] = if h == Hand.Left then d.leftArm else d.rightArm
  private def handW(d: DancerPose, a: ArmPose): Vec3 = Vec3.toWorld(d.placement, a.hand)
  private def shoulderW(d: DancerPose, a: ArmPose): Vec3 = Vec3.toWorld(d.placement, a.shoulder)

  test("auto leaves every position exactly as it was, with no adjustments (Open's default Hip planes aside)") {
    Position.values.foreach { p =>
      StaticPose.of(p, HandPlanes.Auto) shouldBe StaticPose.of(p)
      if p == Position.Open then StaticPose.of(p).adjustments.map(_.plane) shouldBe List(HandPlane.Hip, HandPlane.Hip)
      else if p == Position.SieteFollower then StaticPose.of(p).adjustments.map(_.plane) shouldBe List(HandPlane.NeckShoulder, HandPlane.Hip) // Siete: default planes, like Open
      else if p == Position.FalseSieteFollower || p == Position.SieteLeader || p == Position.FalseSieteLeader then StaticPose.of(p).adjustments.map(_.plane).toSet shouldBe Set(HandPlane.Hip, HandPlane.NeckShoulder) // mirrored Siete
      else StaticPose.of(p).adjustments shouldBe Nil
      StaticPose.unshifted(p, HandPlanes.Auto) shouldBe StaticPose.unshifted(p)
    }
  }

  test("the default leader hand heights are unchanged (regression of the auto geometry)") {
    def y(p: Position, h: Hand): Double =
      val s = StaticPose.of(p); handW(s.leader, arm(s.leader, h).get).y
    y(Position.Closed, Hand.Left) shouldBe 1.435 +- 1e-9
    y(Position.Closed, Hand.Right) shouldBe 1.435 +- 1e-9
    y(Position.HalfOpen, Hand.Left) shouldBe HoldSolver.RelaxedHoldHeight +- 1e-9
    y(Position.Open, Hand.Left) shouldBe HandPlane.Hip.height +- 1e-9
    y(Position.SieteFollower, Hand.Left) shouldBe HandPlane.NeckShoulder.height +- 1e-9 // SieteFollower: shoulder height
  }

  test("a plane puts the leader's hand at the plane height within 1 cm, or clamps it to what the arm reaches") {
    for p <- Sample; h <- Hand.values; pl <- Planes do
      val auto = StaticPose.of(p)
      if arm(auto.leader, h).isDefined then
        val s   = StaticPose.of(p, planes(h, pl))
        val a   = arm(s.leader, h).get
        val adj = s.adjustments.find(_.hand == h).get
        adj.plane shouldBe pl
        adj.requested shouldBe pl.height +- 1e-12
        handW(s.leader, a).y shouldBe adj.actual +- 1e-9
        if adj.reachClamped then
          // clamped: a leader or follower arm in the hold is fully stretched at the limit (or the hands cannot meet)
          val stretch = (shoulderW(s.leader, a).distance(handW(s.leader, a)))
          stretch should be <= ArmProportions.Reach + 1e-6
          adj.actual should not be pl.height +- 1e-3
        else handW(s.leader, a).y shouldBe pl.height +- 0.01
  }

  test("a clamped plane lies at the reach limit of the arms that hold the point") {
    // TopShelf in HalfOpen's joined hold: nobody can reach 2.13 m, the joined hands stop where an arm is stretched
    val s   = StaticPose.of(Position.HalfOpen, planes(Hand.Left, HandPlane.TopShelf))
    val adj = s.adjustments.find(_.hand == Hand.Left).get
    adj.reachClamped shouldBe true
    adj.actual should be < HandPlane.TopShelf.height
    val la = s.leader.leftArm.get
    val fa = s.follower.rightArm.get
    val stretched = List(shoulderW(s.leader, la).distance(handW(s.leader, la)), shoulderW(s.follower, fa).distance(handW(s.follower, fa)))
    stretched.max shouldBe ArmProportions.Reach +- 1e-3
  }

  // Cuddle's hip pair (his right hand, her left hand) is not joined (Marko, 2026-12-12): separate targets, no plane; see CuddlePoseSpec
  test("joined hands stay together at the plane height in every hand-to-hand hold") {
    for p <- Hold; pl <- Planes do
      val auto = StaticPose.of(p)
      Hand.values.filter(h => arm(auto.leader, h).isDefined && !(p == Position.HalfOpen && h == Hand.Right) && !(p == Position.Cuddle && h == Hand.Right)).foreach { h =>
        val s  = StaticPose.of(p, planes(h, pl))
        val la = arm(s.leader, h).get
        val partner = auto.position.handholds.flatMap(_.pairs).collectFirst { case (lh, fh) if lh == h => fh }.get
        val fa = arm(s.follower, partner).get
        handW(s.leader, la).distance(handW(s.follower, fa)) should be < 1e-6
        // the hold moves only vertically: the horizontal meeting point is the one the solver computed
        val al = arm(auto.leader, h).get
        handW(s.leader, la).x shouldBe handW(auto.leader, al).x +- 1e-6
        handW(s.leader, la).z shouldBe handW(auto.leader, al).z +- 1e-6
      }
  }

  test("HalfOpen: the joined hands (leader left, follower right) move together, the other contacts stay") {
    val auto = StaticPose.of(Position.HalfOpen)
    val s    = StaticPose.of(Position.HalfOpen, planes(Hand.Left, HandPlane.Hip))
    handW(s.leader, s.leader.leftArm.get).y shouldBe HandPlane.Hip.height +- 0.01
    handW(s.follower, s.follower.rightArm.get).y shouldBe HandPlane.Hip.height +- 0.01
    s.leader.rightArm shouldBe auto.leader.rightArm
    s.follower.leftArm shouldBe auto.follower.leftArm
  }

  test("hands too far apart to meet: the straight arms point at the plane, both at the same height") {
    val l0 = TestPoses.pose(Vec2(-0.75, 0), TestPoses.East)
    val f0 = TestPoses.pose(Vec2(0.75, 0), TestPoses.West)
    def solve(pl: HandPlane) =
      HoldSolver.solve(Holds.of(HandHold.LeftRight).withPlane(Hand.Left, Some(pl)), FollowerRule.Mirror, l0, f0)
    for pl <- Planes do
      val a = solve(pl)
      val l = handW(l0, a.leader.left.get)
      val f = handW(f0, a.follower.right.get)
      l.y shouldBe f.y +- 1e-6
      a.leader.left.get.status shouldBe IKStatus.TooFar
    val up   = solve(HandPlane.TopShelf)
    val down = solve(HandPlane.Hip)
    handW(l0, up.leader.left.get).y should be > 1.5
    handW(l0, down.leader.left.get).y should be < 1.5
    up.adjustments.head.reachClamped shouldBe true
  }

  test("Closed: a plane overrides the contact height; the hand leaves the shoulder blade when the plane is far from it") {
    val auto  = StaticPose.of(Position.Closed)
    val chest = StaticPose.of(Position.Closed, planes(Hand.Right, HandPlane.Chest))
    chest.adjustments.head.detachedContact shouldBe false
    chest.adjustments.head.reachClamped shouldBe false
    handW(chest.leader, chest.leader.rightArm.get).y shouldBe HandPlane.Chest.height +- 0.01
    val low = StaticPose.of(Position.Closed, planes(Hand.Right, HandPlane.SolarPlexus))
    low.adjustments.head.detachedContact shouldBe true
    handW(low.leader, low.leader.rightArm.get).y shouldBe HandPlane.SolarPlexus.height +- 0.01
    // the other leader hand and both follower hands are untouched
    low.leader.leftArm shouldBe auto.leader.leftArm
    low.follower shouldBe auto.follower
    // horizontal target unchanged
    val a = handW(auto.leader, auto.leader.rightArm.get)
    val b = handW(low.leader, low.leader.rightArm.get)
    b.x shouldBe a.x +- 1e-6
    b.z shouldBe a.z +- 1e-6
  }

  test("Closed with ShoulderBlade keeps the leader's hand exactly where auto puts it, on the shoulder blade") {
    val auto = StaticPose.of(Position.Closed)
    for h <- Hand.values do
      val s = StaticPose.of(Position.Closed, planes(h, HandPlane.ShoulderBlade))
      s.adjustments.find(_.hand == h).get.detachedContact shouldBe false
      s.adjustments.find(_.hand == h).get.reachClamped shouldBe false
      s.leader shouldBe auto.leader
  }

  test("planes of both leader hands are independent") {
    val s = StaticPose.of(Position.Closed, HandPlanes(Some(HandPlane.NeckShoulder), Some(HandPlane.Chest)))
    handW(s.leader, s.leader.leftArm.get).y shouldBe HandPlane.NeckShoulder.height +- 0.01
    handW(s.leader, s.leader.rightArm.get).y shouldBe HandPlane.Chest.height +- 0.01
    s.adjustments.map(_.hand).toSet shouldBe Set(Hand.Left, Hand.Right)
  }

  test("a plane on a free hand changes nothing (no arm, no horizontal target)") {
    // no position has a free hand any more (the Shadow positions hold both pairs): solve a LeftRight hold on Shadow Leader's bodies
    val st    = StaticPose.of(Position.ShadowLeader)
    val holds = Holds.of(HandHold.LeftRight)
    val base  = HoldSolver.solve(holds, FollowerRule.Parallel, st.leader, st.follower)
    Planes.foreach { pl =>
      val a = HoldSolver.solve(holds.copy(planes = planes(Hand.Right, pl)), FollowerRule.Parallel, st.leader, st.follower)
      a shouldBe base
      a.adjustments shouldBe Nil
    }
  }

  test("clampToReach also keeps the target out of the band where the arm cannot fold (closer than 7 cm)") {
    val sh = Vec3(0, 1.5, 0)
    val (y, clamped) = HoldSolver.clampToReach(1.5, 0.02, 0, List(sh))
    clamped shouldBe true
    Vec3(0.02, y, 0).distance(sh) should be >= 0.07
  }

  test("clampToReach keeps reachable heights and clamps unreachable ones") {
    val sh = Vec3(0, 1.5, 0)
    HoldSolver.clampToReach(1.4, 0.2, 0, List(sh)) shouldBe (1.4, false)
    val (hi, c1) = HoldSolver.clampToReach(2.5, 0.2, 0, List(sh))
    c1 shouldBe true
    Vec3(0.2, hi, 0).distance(sh) shouldBe ArmProportions.Reach +- 1e-5
    val (lo, c2) = HoldSolver.clampToReach(0.0, 0.2, 0, List(sh))
    c2 shouldBe true
    lo should be < 1.5
    // two shoulders: the tighter one decides
    val far = Vec3(0.5, 1.5, 0)
    val (y2, _) = HoldSolver.clampToReach(2.5, 0.25, 0, List(sh, far))
    Vec3(0.25, y2, 0).distance(sh) should be <= ArmProportions.Reach
    Vec3(0.25, y2, 0).distance(far) should be <= ArmProportions.Reach
  }
