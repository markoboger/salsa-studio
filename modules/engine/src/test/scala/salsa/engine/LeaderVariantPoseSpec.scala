package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import SieteVariantMeasure.*

/** Siete Leader and False Siete Leader (Marko, 2026-12-12 18:11 / 18:18): the Follower variants with the roles reversed,
  * mirrored across the cross line (x = 0.12, Open's centre plane), so the leader still faces +x and the follower makes
  * the forward step. Derived from the Follower figures (see RoleSwappedGeometry).
  *
  * @param position the figure under test
  * @param source   the Follower figure it is derived from
  * @param side     +1 if the leader stands on the +z side of the yellow line, -1 on the -z side
  * @param shoulderHand the leader's hand of the shoulder-height pair (his other hand is behind his back)
  */
abstract class LeaderVariantPoseSpec(position: Position, source: Position, side: Double, shoulderHand: Hand) extends AnyFunSuite with Matchers:
  private val s   = StaticPose.of(position)
  private val src = StaticPose.of(source)
  private val Eps = 1e-9
  private val hipHand = shoulderHand.other
  private def mx(v: Vec3): Vec3 = PairMirror.acrossOpenCentre(v)
  private val name = position.toString

  test(name + ": every joint is the " + source + " joint of the other dancer reflected across x = 0.12, left and right swapped") {
    for d <- Dancer.values do
      val a = s.dancer(d); val b = src.dancer(d.other)
      withClue(d.toString + " pelvis: ") { pelvis(a).distance(mx(pelvis(b))) should be < Eps }
      withClue(d.toString + " ankle height: ") { math.abs(pelvis(a).y - pelvis(b).y) should be < Eps }
      withClue(d.toString + " facing: ") { facingDir(a).distance(PairMirror.acrossOpenCentreDir(facingDir(b))) should be < Eps }
      for h <- Hand.values do
        withClue(d.toString + " " + h + " ankle: ") { ankle(a, h).distance(mx(ankle(b, h.other))) should be < Eps }
        withClue(d.toString + " " + h + " shoulder: ") { shoulder(a, h).distance(mx(shoulder(b, h.other))) should be < Eps }
        withClue(d.toString + " " + h + " elbow: ") { elbow(a, h).distance(mx(elbow(b, h.other))) should be < 1e-6 }
        withClue(d.toString + " " + h + " wrist: ") { wrist(a, h).distance(mx(wrist(b, h.other))) should be < 1e-6 }
        withClue(d.toString + " " + h + " hand: ") { hand(a, h).distance(mx(hand(b, h.other))) should be < 1e-6 }
        elbowAngle(a, h) shouldBe elbowAngle(b, h.other) +- 1e-4
        arm(a, h).status shouldBe arm(b, h.other).status
  }

  test(name + ": placement: the leader takes the follower's spot and still faces +x, the follower takes the leader's spot and makes the forward step") {
    val open = StaticPose.of(Position.Open)
    for d <- Dancer.values do
      val p = position.placement(d); val q = source.placement(d.other)
      p.anchor.x shouldBe 0.24 - q.anchor.x +- Eps
      p.anchor.z shouldBe q.anchor.z +- Eps
    facingDir(s.leader).x shouldBe 1.0 +- Eps
    facingDir(s.follower).x shouldBe -1.0 +- Eps
    pelvis(s.leader).x shouldBe -0.18 +- Eps   // Open's leader spot: no forward step for him
    pelvis(s.follower).x shouldBe 0.12 +- Eps  // she moved 0.30 m forward (towards -x)
    pelvis(s.leader).z shouldBe side * 0.2225 +- Eps
    pelvis(s.follower).z shouldBe -side * 0.2225 +- Eps
    for d <- Dancer.values do
      val dl = local(s.dancer(d), pelvis(s.dancer(d))) - local(s.dancer(d), pelvis(open.dancer(d)))
      withClue(d.toString + " displacement from Open in own frame (x = left, z = forward): ") {
        dl.x shouldBe -side * 0.2225 +- Eps // the leader faces +x (his left is -z), the follower -x (her left is +z)
        dl.z shouldBe (if d == Dancer.Follower then Position.SieteFollowerLeaderForward else 0.0) +- Eps
      }
    position.handholds shouldBe Set(HandHold.BothHands)
    position.contacts shouldBe Set.empty[Contact]
    position.followerRule shouldBe FollowerRule.Mirror
  }

  test(name + ": the hip pair: his " + hipHand + " hand is behind his back on his " + shoulderHand + " hip at hip level, held by her " + hipHand.other + " hand (gap 0)") {
    val a = hand(s.leader, hipHand); val b = hand(s.follower, hipHand.other)
    info("hip pair at " + a + ", gap " + a.distance(b))
    a.distance(b) should be < 1e-6
    a.y shouldBe HandPlane.Hip.height +- Eps
    val l = local(s.leader, a)
    l.x shouldBe shoulderHand.lateralSign * SieteFollowerGeometry.HipToRight +- Eps // on the hip of his shoulder-pair side
    l.z shouldBe -SieteFollowerGeometry.HipBehind +- Eps
    local(s.leader, elbow(s.leader, hipHand)).z should be < 0.0 // his arm goes behind his back
    // her arm to it is almost straight, as his was in the Follower figure
    elbowAngle(s.follower, hipHand.other) should be >= 170.0
    for (d, h) <- List((s.leader, hipHand), (s.follower, hipHand.other)) do arm(d, h).status shouldBe IKStatus.Reached
  }

  test(name + ": the shoulder pair: his " + shoulderHand + " and her " + shoulderHand.other + " hand meet (gap 0) at 1.50 m, 0.27 m in front of her shoulder, 2 to 4 cm past his shoulder plane; her elbow about 49 degrees") {
    val a = hand(s.leader, shoulderHand); val b = hand(s.follower, shoulderHand.other)
    a.distance(b) should be < 1e-6
    a.y shouldBe HandPlane.NeckShoulder.height +- Eps
    val hers = shoulder(s.follower, shoulderHand.other)
    (a - hers).length shouldBe SieteFollowerGeometry.ShoulderForward +- 1e-9
    a.z shouldBe hers.z +- 1e-9
    // towards her front: she faces -x
    (hers.x - a.x) shouldBe SieteFollowerGeometry.ShoulderForward +- 1e-9
    val hisPlane = shoulder(s.leader, shoulderHand).x
    (a.x - hisPlane) should be >= 0.02
    (a.x - hisPlane) should be <= 0.04
    elbowAngle(s.follower, shoulderHand.other) shouldBe 49.2 +- 0.5
    arm(s.leader, shoulderHand).status shouldBe IKStatus.Reached
    arm(s.follower, shoulderHand.other).status shouldBe IKStatus.Reached
  }

  test(name + ": his " + shoulderHand + " elbow lies in the vertical plane through his shoulder and hand (under 5 mm), hanging at about 1.28 m") {
    val e = elbow(s.leader, shoulderHand)
    info(describe(s, Dancer.Leader, shoulderHand) + ", plane distance " + planeDistance(s.leader, shoulderHand, e) * 1000 + " mm")
    planeDistance(s.leader, shoulderHand, e) should be < 0.005
    e.y shouldBe 1.28 +- 0.01
    e.y should be < shoulder(s.leader, shoulderHand).y
  }

  test(name + ": both dancers stand at the yellow line but not on it, on opposite sides") {
    val lineHalf = 0.035 / 2
    def edges(d: DancerPose) = for leg <- List(d.leftLeg, d.rightLeg); sh = CoupleShift.shoe(d, leg); c <- List(sh.minZ, sh.maxZ) yield c
    edges(s.leader).foreach(z => (z * side) should be >= lineHalf)
    edges(s.follower).foreach(z => (-z * side) should be >= lineHalf)
    for e <- List(edges(s.leader), edges(s.follower)) do
      val near = e.map(math.abs).min - lineHalf
      near should be > 0.01
      near should be <= 0.06
  }

  test(name + ": all four arms report their positions and clipping; the figure stays within the Siete bound, depths are listed against " + source) {
    AllArms.foreach((n, d, h) => info(describe(s, d, h)))
    val w = worstPerArm(s); val ws = worstPerArm(src)
    w.foreach((a, n, c) => info("worst " + a + ": " + n + " " + "%.1f".format(c * 1000) + " mm"))
    ws.foreach((a, n, c) => info(source.toString + " worst " + a + ": " + n + " " + "%.1f".format(c * 1000) + " mm"))
    // the arm that swung to the shoulder pair of the follower's side stays clear of her torso like Siete's leader arm did
    clearances(s, List(("F.shoulderPair", Dancer.Follower, shoulderHand.other))).head._2 should be >= 0.0
    w.map(_._3).min should be >= -0.090
    (s.leader.leftArm.toList ++ s.leader.rightArm.toList ++ s.follower.leftArm.toList ++ s.follower.rightArm.toList).map(_.status).toSet shouldBe Set(IKStatus.Reached)
  }

  test(name + ": default planes, dropdown and persistence") {
    s.adjustments.map(a => a.hand -> a.plane).toSet shouldBe Set(shoulderHand -> HandPlane.NeckShoulder, hipHand -> HandPlane.Hip)
    s.adjustments.foreach(_.reachClamped shouldBe false)
    Position.values.toList should contain(position)
    val st = PlaybackState.Default.copy(position = Some(position))
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(position)
  }

class SieteLeaderPoseSpec extends LeaderVariantPoseSpec(Position.SieteLeader, Position.SieteFollower, 1.0, Hand.Left):
  test("SieteLeader mirrored across the yellow line is FalseSieteLeader (same roles, left and right swapped)") {
    val a = StaticPose.of(Position.SieteLeader); val b = StaticPose.of(Position.FalseSieteLeader)
    for d <- Dancer.values; h <- Hand.values do
      PairMirror.acrossLine(hand(a.dancer(d), h)).distance(hand(b.dancer(d), h.other)) should be < 1e-6
      PairMirror.acrossLine(elbow(a.dancer(d), h)).distance(elbow(b.dancer(d), h.other)) should be < 1e-6
  }

class FalseSieteLeaderPoseSpec extends LeaderVariantPoseSpec(Position.FalseSieteLeader, Position.FalseSieteFollower, -1.0, Hand.Right)
