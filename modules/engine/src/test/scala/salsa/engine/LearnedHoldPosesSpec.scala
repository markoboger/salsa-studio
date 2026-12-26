package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, Hand, HandHold, Position}

class LearnedHoldPosesSpec extends AnyFunSuite with Matchers:
  private def yawFrame(origin: Vec3, deg: Double) = DancerFrame(origin, Quat.yaw(math.toRadians(deg)))

  /** Builds a dancer snapshot from local arm vectors (upper-body frame) and a yaw. */
  private def dancer(origin: Vec3, yawDeg: Double, ll: (Vec3, Vec3), lr: (Vec3, Vec3)): DancerArmSnapshot =
    val f = yawFrame(origin, yawDeg)
    val ls = origin + f.dirToWorld(Vec3(0.2, 0.1, 0))
    val rs = origin + f.dirToWorld(Vec3(-0.2, 0.1, 0))
    def chain(sh: Vec3, a: (Vec3, Vec3)) = ArmChain(sh, sh + f.dirToWorld(a._1), sh + f.dirToWorld(a._2))
    val left = chain(ls, ll)
    val right = chain(rs, lr)
    DancerArmSnapshot(f, ls, rs, left, right, Map(
      "left-hand" -> left.hand, "right-hand" -> right.hand,
      "left-shoulder" -> ls, "right-shoulder" -> rs, "chest" -> origin))

  private val lArms = (Vec3(0.05, -0.25, 0.1), Vec3(0.0, -0.3, 0.3))
  private val rArms = (Vec3(-0.1, -0.2, 0.12), Vec3(-0.25, -0.15, 0.25))

  test("dancer-local offsets rotate with the dancer: 90 and 180 degrees turn the world offset identically") {
    val off = Vec3(0.1, 0.05, -0.2)
    for deg <- Seq(90.0, 180.0, -90.0, 37.0) do
      val f0 = yawFrame(Vec3.Zero, 0)
      val f1 = yawFrame(Vec3(1, 0, 2), deg)
      val world0 = f0.dirToWorld(off)
      val world1 = f1.dirToWorld(off)
      world1.distance(Quat.yaw(math.toRadians(deg)).rotate(world0)) should be < 1e-9
      f1.dirToLocal(world1).distance(off) should be < 1e-9
    yawFrame(Vec3.Zero, 90).dirToWorld(Vec3(0, 0, 1)).distance(Vec3(1, 0, 0)) should be < 1e-9
  }

  test("a stored local correction gives the same edited arm relative to the dancer after a 90/180 degree turn") {
    val chain0 = ArmChain(Vec3(0.2, 1.4, 0), Vec3(0.25, 1.13, 0.03), Vec3(0.22, 0.87, 0.12))
    val target = ArmTarget(hand = Some(Vec3(0.05, 0.1, 0.02)))
    val s0 = ArmIk.solve(chain0, ArmTarget(hand = target.hand.map(yawFrame(Vec3.Zero, 0).dirToWorld)))
    for deg <- Seq(90.0, 180.0) do
      val q = Quat.yaw(math.toRadians(deg))
      val pivot = Vec3(0, 0, 0)
      def rot(v: Vec3) = pivot + q.rotate(v - pivot) + Vec3(0.7, 0, -0.3)
      val chain1 = ArmChain(rot(chain0.shoulder), rot(chain0.elbow), rot(chain0.hand))
      val s1 = ArmIk.solve(chain1, ArmTarget(hand = target.hand.map(yawFrame(Vec3.Zero, deg).dirToWorld)))
      s1.hand.distance(rot(s0.hand)) should be < 1e-9
      s1.elbow.distance(rot(s0.elbow)) should be < 1e-9
  }

  test("hold keys: Open is keyed by handhold, Closed / HalfOpen by position only") {
    HoldKey.of(Position.Open, Some(HandHold.LeftRight)).id shouldBe "Open/LeftRight"
    HoldKey.of(Position.Closed, Some(HandHold.LeftRight)).id shouldBe "Closed"
    HoldKey.parse("Open/RightLeft") shouldBe Some(HoldKey(Position.Open, Some(HandHold.RightLeft)))
    HoldKey.parse("HalfOpen") shouldBe Some(HoldKey(Position.HalfOpen, None))
    HoldKey.parse("Nope") shouldBe None
  }

  test("capture stores the arms in dancer-local coordinates and detects partner hand contacts") {
    val leader = dancer(Vec3(0, 1.0, 0), 0, lArms, rArms)
    // follower faces the leader (180 deg); put follower's right hand onto the leader's left hand
    val follower0 = dancer(Vec3(0, 1.0, 0.6), 180, lArms, rArms)
    val hold = LearnedHoldPoses.capture(leader, follower0, "BasicStep", 0.0)
    hold.leaderLeft.elbow.distance(lArms._1) should be < 1e-9
    hold.leaderLeft.hand.distance(lArms._2) should be < 1e-9
    hold.followerRight.hand.distance(rArms._2) should be < 1e-9
    // same local arms regardless of the dancers' orientation
    val turned = LearnedHoldPoses.capture(dancer(Vec3(2, 1.0, 1), 90, lArms, rArms), dancer(Vec3(2, 1, 1.6), 270, lArms, rArms), "X", 1.0)
    turned.leaderRight.hand.distance(hold.leaderRight.hand) should be < 1e-9
    turned.followerLeft.elbow.distance(hold.followerLeft.elbow) should be < 1e-9
  }

  test("partner contact: nearest partner anchor within the threshold is recorded with its offset") {
    val leader = dancer(Vec3(0, 1.0, 0), 0, lArms, rArms)
    val partner = dancer(Vec3(0, 1.0, 0.5), 180, lArms, rArms)
    val near = partner.right.hand + Vec3(0.01, 0, 0)
    val c = LearnedHoldPoses.nearestContact(near, partner)
    c.map(_.anchor) shouldBe Some("right-hand")
    c.get.distance should be < 0.02
    LearnedHoldPoses.nearestContact(partner.right.hand + Vec3(0, 2, 0), partner) shouldBe None
  }

  test("learned holds survive a JSON round-trip") {
    val leader = dancer(Vec3(0, 1.0, 0), 0, lArms, rArms)
    val follower = dancer(Vec3(0, 1.0, 0.6), 180, lArms, rArms)
    val lib = LearnedHoldLibrary.Empty
      .learn(HoldKey.of(Position.Closed, None), LearnedHoldPoses.capture(leader, follower, "BasicStep", 0.0))
      .learn(HoldKey.of(Position.Open, Some(HandHold.RightLeft)), LearnedHoldPoses.capture(leader, follower, "Crossbody Lead", 3.0))
    LearnedHoldCodec.decode(LearnedHoldCodec.encode(lib)).map(LearnedHoldCodec.encode) shouldBe Right(LearnedHoldCodec.encode(lib))
    lib.remove(HoldKey.of(Position.Closed, None)).keys.map(_.id) shouldBe Vector("Open/RightLeft")
    LearnedHoldCodec.decode("broken").isLeft shouldBe true
  }

  test("applying a learned hold to a rotated dancer reproduces the learned arm pose relative to the dancer") {
    val leader = dancer(Vec3(0, 1.0, 0), 0, lArms, rArms)
    val follower = dancer(Vec3(0, 1.0, 0.6), 180, lArms, rArms)
    val hold = LearnedHoldPoses.capture(leader, follower, "BasicStep", 0.0).copy(contacts = Map.empty)
    // another figure: different animated arms, leader turned by 120 degrees and moved
    val other = (Vec3(0.1, -0.2, 0.05), Vec3(0.15, -0.35, 0.1))
    val l2 = dancer(Vec3(1, 1.0, -1), 120, lArms, rArms)
    val f2 = dancer(Vec3(1, 1.0, -0.4), 300, lArms, rArms)
    val targets = LearnedHoldPoses.applyTo(hold, Dancer.Leader, l2, f2, s => l2.chain(s))
    for s <- Seq(Hand.Left, Hand.Right) do
      val src = l2.chain(s)
      val t = targets(s)
      val world = ArmTarget(t.elbow.map(l2.frame.dirToWorld), t.hand.map(l2.frame.dirToWorld))
      val sol = ArmIk.solve(src, world)
      val la = hold.arm(Dancer.Leader, s)
      val shoulder = if s == Hand.Left then l2.leftShoulder else l2.rightShoulder
      sol.hand.distance(shoulder + l2.frame.dirToWorld(la.hand)) should be < 1e-6
      sol.elbow.distance(shoulder + l2.frame.dirToWorld(la.elbow)) should be < 1e-6
      // local pose equals the learned one
      l2.frame.dirToLocal(sol.hand - shoulder).distance(la.hand) should be < 1e-6
  }

  test("a learned hand contact follows the partner") {
    val partner = dancer(Vec3(0, 1.0, 0.5), 180, lArms, rArms)
    val leader = dancer(Vec3(0, 1.0, 0), 0, lArms, rArms)
    val contact = PartnerContact("right-hand", Vec3(0.01, 0, 0), 0.01)
    val hold = LearnedHoldPoses.capture(leader, partner, "F", 0).copy(contacts = Map(ArmKey(Dancer.Leader, Hand.Left) -> contact))
    val moved = dancer(Vec3(0.3, 1.0, 0.5), 180, lArms, rArms)
    val t = LearnedHoldPoses.applyTo(hold, Dancer.Leader, leader, moved, s => leader.chain(s))(Hand.Left)
    val handTarget = leader.chain(Hand.Left).hand + leader.frame.dirToWorld(t.hand.get)
    handTarget.distance(moved.right.hand + moved.frame.dirToWorld(Vec3(0.01, 0, 0))) should be < 1e-9
  }
