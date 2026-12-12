package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import SieteVariantMeasure.*

/** False Siete Follower (Marko, 2026-12-12 18:10): the exact mirror image of Siete Follower across the yellow line
  * (world z -> -z, left and right swapped). Leader and follower swap sides of the line; both dancers are one cell to
  * their own right; the leader one cell plus a quarter step forward. His left hand holds her right hand behind her back
  * on her left hip at hip level; his right hand and her left hand meet at shoulder height, close in front of his right
  * shoulder (his right elbow sharply bent); her left elbow hangs in the vertical plane of her left shoulder and hand.
  */
class FalseSieteFollowerPoseSpec extends AnyFunSuite with Matchers:
  private val siete = StaticPose.of(Position.SieteFollower)
  private val s     = StaticPose.of(Position.FalseSieteFollower)
  private val Eps   = 1e-9
  private def m(v: Vec3): Vec3 = PairMirror.acrossLine(v)

  test("every joint of False Siete Follower is the Siete Follower joint reflected across the yellow line, left and right swapped") {
    for d <- Dancer.values do
      val a = s.dancer(d); val b = siete.dancer(d)
      withClue(d.toString + " pelvis: ") { pelvis(a).distance(m(pelvis(b))) should be < Eps }
      withClue(d.toString + " facing: ") { facingDir(a).distance(m(facingDir(b))) should be < Eps }
      for h <- Hand.values do
        withClue(d.toString + " " + h + " ankle: ") { ankle(a, h).distance(m(ankle(b, h.other))) should be < Eps }
        withClue(d.toString + " " + h + " shoulder: ") { shoulder(a, h).distance(m(shoulder(b, h.other))) should be < Eps }
        withClue(d.toString + " " + h + " elbow: ") { elbow(a, h).distance(m(elbow(b, h.other))) should be < 1e-6 }
        withClue(d.toString + " " + h + " wrist: ") { wrist(a, h).distance(m(wrist(b, h.other))) should be < 1e-6 }
        withClue(d.toString + " " + h + " hand: ") { hand(a, h).distance(m(hand(b, h.other))) should be < 1e-6 }
        elbowAngle(a, h) shouldBe elbowAngle(b, h.other) +- 1e-4
        arm(a, h).status shouldBe arm(b, h.other).status
  }

  test("placement: the Siete placements mirrored, both dancers one cell to their own right, the leader 0.30 m forward, sides of the line swapped") {
    for d <- Dancer.values do
      val p = Position.FalseSieteFollower.placement(d); val q = Position.SieteFollower.placement(d)
      p.anchor.x shouldBe q.anchor.x +- Eps
      p.anchor.z shouldBe -q.anchor.z +- Eps
    pelvis(s.leader).x shouldBe 0.12 +- Eps
    pelvis(s.leader).z shouldBe 0.2225 +- Eps
    pelvis(s.follower).x shouldBe 0.42 +- Eps
    pelvis(s.follower).z shouldBe -0.2225 +- Eps
    facingDir(s.leader).x shouldBe 1.0 +- Eps
    facingDir(s.follower).x shouldBe -1.0 +- Eps
    // own right: facing east the leader's right is +z, facing west the follower's right is -z
    val open = StaticPose.of(Position.Open)
    for d <- Dancer.values do
      val dl = local(s.dancer(d), pelvis(s.dancer(d))) - local(s.dancer(d), pelvis(open.dancer(d)))
      dl.x shouldBe -Position.SieteFollowerLeftShift +- Eps // dancer-local x is left: negative = to the right
      dl.z shouldBe (if d == Dancer.Leader then Position.SieteFollowerLeaderForward else 0.0) +- Eps
    Position.FalseSieteFollower.handholds shouldBe Set(HandHold.BothHands)
    Position.FalseSieteFollower.contacts shouldBe Set.empty[Contact]
    Position.FalseSieteFollower.followerRule shouldBe FollowerRule.Mirror
  }

  test("the hip pair: his left hand holds her right hand (gap 0) at hip level on her left hip, 0.128 m behind her centre") {
    val a = hand(s.leader, Hand.Left); val b = hand(s.follower, Hand.Right)
    info("hip pair at " + a + ", gap " + a.distance(b))
    a.distance(b) should be < 1e-6
    a.y shouldBe HandPlane.Hip.height +- Eps
    a.distance(Vec3(0.548, 1.05, -0.0725)) should be < 1e-9
    a.distance(FalseSieteFollowerGeometry.hipHand(s.leader, s.follower)) should be < 1e-9
    local(s.follower, a).x shouldBe SieteFollowerGeometry.HipToRight +- Eps // her left is local +x
    local(s.follower, a).z shouldBe -SieteFollowerGeometry.HipBehind +- Eps
    elbowAngle(s.leader, Hand.Left) should be >= 170.0 // his left arm almost straight
    math.abs(local(s.leader, elbow(s.leader, Hand.Left)).x) should be < 0.25
    local(s.follower, elbow(s.follower, Hand.Right)).z should be < 0.0 // her right arm goes behind her back
  }

  test("the shoulder pair: his right hand and her left hand meet (gap 0) at 1.50 m, 0.27 m in front of his right shoulder, 2 to 4 cm past her shoulder plane; his right elbow about 49 degrees") {
    val a = hand(s.leader, Hand.Right); val b = hand(s.follower, Hand.Left)
    info(describe(s, Dancer.Leader, Hand.Right))
    a.distance(b) should be < 1e-6
    a.distance(Vec3(0.39, 1.50, 0.4225)) should be < 1e-9
    a.distance(FalseSieteFollowerGeometry.shoulderHand(s.leader, s.follower)) should be < 1e-9
    val sr = shoulder(s.leader, Hand.Right)
    (a - sr).length shouldBe SieteFollowerGeometry.ShoulderForward +- 1e-9
    a.z shouldBe sr.z +- 1e-9
    elbowAngle(s.leader, Hand.Right) shouldBe 49.2 +- 0.5
    val herPlane = shoulder(s.follower, Hand.Left).x
    (herPlane - a.x) should be >= 0.02
    (herPlane - a.x) should be <= 0.04
  }

  test("her left elbow lies in the vertical plane through her left shoulder and hand (under 5 mm), hanging at about 1.28 m") {
    val e = elbow(s.follower, Hand.Left)
    info(describe(s, Dancer.Follower, Hand.Left) + ", plane distance " + planeDistance(s.follower, Hand.Left, e) * 1000 + " mm")
    planeDistance(s.follower, Hand.Left, e) should be < 0.005
    e.y shouldBe 1.28 +- 0.01
    e.y should be < shoulder(s.follower, Hand.Left).y
  }

  test("both dancers stand at the yellow line but not on it, on swapped sides: the leader on +z, the follower on -z") {
    val lineHalf = 0.035 / 2
    def edges(d: DancerPose) = for leg <- List(d.leftLeg, d.rightLeg); sh = CoupleShift.shoe(d, leg); c <- List(sh.minZ, sh.maxZ) yield c
    edges(s.leader).foreach(z => z should be >= lineHalf)
    edges(s.follower).foreach(z => z should be <= -lineHalf)
    (edges(s.leader).min - lineHalf) should be > 0.01
    (edges(s.leader).min - lineHalf) should be <= 0.06
    (-edges(s.follower).max - lineHalf) should be > 0.01
    (-edges(s.follower).max - lineHalf) should be <= 0.06
  }

  test("clipping: his right (shoulder-height) arm is clear, every bone stays within the Siete bound; the depths equal Siete's mirrored") {
    AllArms.foreach((n, d, h) => info(describe(s, d, h)))
    val w = worstPerArm(s); val ws = worstPerArm(siete)
    w.foreach((a, n, c) => info("worst " + a + ": " + n + " " + "%.1f".format(c * 1000) + " mm"))
    clearances(s, List(("L.right", Dancer.Leader, Hand.Right))).head._2 should be >= 0.0
    w.map(_._3).min should be >= -0.090
    // mirrored arm (left <-> right) has the same worst clearance as in Siete
    def of(l: List[(String, String, Double)], a: String) = l.find(_._1 == a).get._3
    for (a, b) <- List(("L.left", "L.right"), ("L.right", "L.left"), ("F.left", "F.right"), ("F.right", "F.left")) do
      of(w, a) shouldBe of(ws, b) +- 1e-6
  }

  test("default planes, dropdown and persistence: selectable like Siete Follower and survives a reload") {
    s.adjustments.map(a => a.hand -> a.plane).toSet shouldBe Set(Hand.Left -> HandPlane.Hip, Hand.Right -> HandPlane.NeckShoulder)
    s.adjustments.foreach(_.reachClamped shouldBe false)
    Position.values.toList should contain(Position.FalseSieteFollower)
    val st = PlaybackState.Default.copy(position = Some(Position.FalseSieteFollower))
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.FalseSieteFollower)
  }
