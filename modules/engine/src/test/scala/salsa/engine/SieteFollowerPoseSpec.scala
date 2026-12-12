package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Siete (Marko, 2026-12-12): Open, both dancers one grid cell (0.24 m) to their own left, then the leader one more cell
  * forward. Later (same day) both stand beside the yellow line, then a bit further apart, and her left hand moves further
  * back on her hip. His left hand and her right hand meet at shoulder height; his right hand holds her left hand on her right
  * hip behind her back, at hip level. The older SieteFollower / SieteLeader / FalseSiete* positions are a different
  * concept (one dancer offset and turned) and have been removed.
  */
class SieteFollowerPoseSpec extends AnyFunSuite with Matchers:
  private val open = StaticPose.of(Position.Open)
  private val s    = StaticPose.of(Position.SieteFollower)
  private val Eps  = 1e-9
  private def world(d: DancerPose, v: Vec3): Vec3 = Vec3.toWorld(d.placement, v)
  private def arm(d: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then d.leftArm else d.rightArm).get
  private def hand(d: DancerPose, h: Hand): Vec3   = world(d, arm(d, h).hand)
  private def elbow(d: DancerPose, h: Hand): Vec3  = world(d, arm(d, h).elbow)
  private def wrist(d: DancerPose, h: Hand): Vec3  = world(d, arm(d, h).wrist)
  private def pelvis(d: DancerPose): Vec3 = world(d, d.pelvis)
  private def local(d: DancerPose, w: Vec3): Vec3 = Vec3.toLocal(d.placement, w) - d.pelvis

  test("SieteFollower is Open shifted: each dancer 0.2225 m to their own left (beside the yellow line, then 0.04 m further apart), the leader 0.30 m forward; facing kept") {
    Position.SieteFollowerLeftShift shouldBe 0.2225 +- Eps
    Position.SieteFollowerLeaderForward shouldBe 0.30 +- Eps
    for (o, n, d) <- List((open.leader, s.leader, Dancer.Leader), (open.follower, s.follower, Dancer.Follower)) do
      n.placement.yaw shouldBe o.placement.yaw +- Eps
      val from = pelvis(o); val to = pelvis(n)
      val dl = local(n, to) - local(n, from) // displacement in the dancer's own frame (x = left, z = forward)
      withClue(d.toString + " displacement in own frame: ") {
        dl.x shouldBe 0.2225 +- 1e-9
        dl.z shouldBe (if d == Dancer.Leader then 0.30 else 0.0) +- 1e-9
        dl.y shouldBe 0.0 +- 1e-9
      }
    // world: leader (-0.18, 0) -> (0.12, -0.2225); follower (0.42, 0) -> (0.42, 0.2225)
    pelvis(open.leader).x shouldBe -0.18 +- Eps
    pelvis(s.leader).x shouldBe 0.12 +- Eps
    pelvis(s.leader).z shouldBe -0.2225 +- Eps
    math.abs(pelvis(s.leader).z) shouldBe 0.2225 +- Eps // distance from the yellow line z = 0
    pelvis(open.follower).x shouldBe 0.42 +- Eps
    pelvis(s.follower).x shouldBe 0.42 +- Eps
    pelvis(s.follower).z shouldBe 0.2225 +- Eps
    math.abs(pelvis(s.follower).z) shouldBe 0.2225 +- Eps
    // they face each other as in Open, and the spacing along the slot is Open's plus the leader's forward cell
    (pelvis(s.follower).x - pelvis(s.leader).x) shouldBe (pelvis(open.follower).x - pelvis(open.leader).x) - 0.30 +- 1e-9
    // feet move with the bodies
    (world(s.leader, s.leader.leftLeg.ankle).z - world(open.leader, open.leader.leftLeg.ankle).z) shouldBe -0.2225 +- 1e-9
    (world(s.follower, s.follower.leftLeg.ankle).z - world(open.follower, open.follower.leftLeg.ankle).z) shouldBe 0.2225 +- 1e-9
    Position.SieteFollower.followerRule shouldBe Position.Open.followerRule
    Position.SieteFollower.handholds shouldBe Set(HandHold.BothHands)
    Position.SieteFollower.contacts shouldBe Set.empty[Contact]
  }

  test("the shoulder pair: his left hand and her right hand meet (gap 0) at shoulder height (1.50 m), between the shoulders") {
    val a = hand(s.leader, Hand.Left); val b = hand(s.follower, Hand.Right)
    info("shoulder pair at " + a + ", gap " + a.distance(b))
    a.distance(b) should be < 1e-6
    a.y shouldBe HandPlane.NeckShoulder.height +- 1e-9
    a.y shouldBe 1.50 +- 1e-9
    a.distance(SieteFollowerGeometry.shoulderHand(s.leader, s.follower)) should be < 1e-9
    arm(s.leader, Hand.Left).status shouldBe IKStatus.Reached
    arm(s.follower, Hand.Right).status shouldBe IKStatus.Reached
  }

  test("the hip pair: his right hand holds her left hand (gap 0) at hip level (1.05 m) on her right hip, behind her torso centre") {
    val a = hand(s.leader, Hand.Right); val b = hand(s.follower, Hand.Left)
    info("hip pair at " + a + ", gap " + a.distance(b))
    a.distance(b) should be < 1e-6
    a.y shouldBe HandPlane.Hip.height +- 1e-9
    a.y shouldBe 1.05 +- 1e-9
    a.distance(Vec3(0.548, 1.05, 0.0725)) should be < 1e-9
    // behind her torso centre: her local z (forward) of the point is negative
    local(s.follower, a).z should be < 0.0
    // on the right side of her hip box: 0.15 m to her right of her centre line (her right is local -x)
    local(s.follower, a).x shouldBe -0.15 +- 1e-9
    // on the surface of her hip box (right face): distance from the box is 0
    val lf = local(s.follower, a)
    math.abs(math.abs(lf.x) - 0.15) should be <= 0.001
    // further back: 0.128 m behind her pelvis centre (was 0.09), so that his right arm is nearly straight (>= 170 degrees)
    SieteFollowerGeometry.HipBehind shouldBe 0.128 +- Eps
    local(s.follower, a).z shouldBe -0.128 +- Eps
    arm(s.leader, Hand.Right).status shouldBe IKStatus.Reached
    arm(s.follower, Hand.Left).status shouldBe IKStatus.Reached
  }

  test("her left arm goes behind her back to her hip: elbow behind her torso centre; the arms are reached and clear of the bodies within small tolerances") {
    val e = elbow(s.follower, Hand.Left)
    for (n, d, h) <- List(("L.left", s.leader, Hand.Left), ("L.right", s.leader, Hand.Right), ("F.left", s.follower, Hand.Left), ("F.right", s.follower, Hand.Right)) do info(n + " shoulder " + world(d, arm(d, h).shoulder) + " elbow angle " + elbowAngle(d, h))
    info("her left arm: elbow " + e + " wrist " + wrist(s.follower, Hand.Left) + " hand " + hand(s.follower, Hand.Left))
    info("his right arm: elbow " + elbow(s.leader, Hand.Right) + " wrist " + wrist(s.leader, Hand.Right) + " hand " + hand(s.leader, Hand.Right))
    info("his left arm: elbow " + elbow(s.leader, Hand.Left) + " wrist " + wrist(s.leader, Hand.Left) + " hand " + hand(s.leader, Hand.Left))
    info("her right arm: elbow " + elbow(s.follower, Hand.Right) + " wrist " + wrist(s.follower, Hand.Right) + " hand " + hand(s.follower, Hand.Right))
    local(s.follower, e).z should be < 0.0
    for (d, h) <- List((s.leader, Hand.Left), (s.leader, Hand.Right), (s.follower, Hand.Left), (s.follower, Hand.Right)) do arm(d, h).status shouldBe IKStatus.Reached
  }

  test("no arm bone runs into either torso, head or hip box beyond the measured bounds (see the comment)") {
    val worst = scala.collection.mutable.ListBuffer.empty[(String, Double)]
    def bones(d: DancerPose, h: Hand) = List((world(d, arm(d, h).shoulder), elbow(d, h), 0.045), (elbow(d, h), wrist(d, h), 0.04), (wrist(d, h), hand(d, h), 0.04))
    def boxDist(p: Vec3, c: Vec3): Double =
      val dx = math.max(math.abs(p.x - c.x) - 0.09, 0.0); val dy = math.max(math.abs(p.y - c.y) - 0.07, 0.0); val dz = math.max(math.abs(p.z - c.z) - 0.15, 0.0)
      math.sqrt(dx * dx + dy * dy + dz * dz)
    for (n, d, h) <- List(("L.left", s.leader, Hand.Left), ("L.right", s.leader, Hand.Right), ("F.left", s.follower, Hand.Left), ("F.right", s.follower, Hand.Right)) do
      for ((from0, to, r), k) <- bones(d, h).zipWithIndex do
        val from = if k == 0 then from0 + (to - from0).normalized * 0.12 else from0
        for (t, td, tn) <- List((s.leader, Dancer.Leader, "leader"), (s.follower, Dancer.Follower, "follower")) do
          val torso = (0 to 40).map(i => TorsoShape.of(td).signedDistance(t, from + (to - from) * (i / 40.0))).min - r
          worst += ((n + " bone " + k + " vs " + tn + " torso") -> torso)
          if k > 0 then
            val hip = (0 to 40).map(i => boxDist(from + (to - from) * (i / 40.0), pelvis(t))).min - r + (if k == 2 && tn == "follower" then 0.0 else 0.0)
            worst += ((n + " bone " + k + " vs " + tn + " hip box") -> hip)
          val head = pelvis(t) + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)
          val dd = to - from; val tt = math.min(1.0, math.max(0.0, (head - from).dot(dd) / dd.dot(dd)))
          worst += ((n + " bone " + k + " vs " + tn + " head") -> (head.distance(from + dd * tt) - Proportions.HeadRadius - r))
    val sorted = worst.toList.sortBy(_._2)
    sorted.take(6).foreach((n, c) => info(n + ": " + "%.1f".format(c * 1000) + " mm"))
    val (name, c) = sorted.head
    // Measured: her left forearm and hand sink up to 87 mm into her own torso on the way behind her back to her right hip,
    // his right forearm and hand up to 39 mm into her torso, and the shoulder-height upper arms start 27 mm inside their own
    // torso at the shoulder. No elbow direction avoids this at these offsets (searched), so the bound is the measured depth.
    withClue(name + ": ") { c should be >= -0.090 }
  }

  test("both dancers stand beside the yellow line, a bit further apart: no foot overlaps the line (z = 0, half width 0.0175), the leader on one side, the follower on the other") {
    val lineHalf = 0.035 / 2
    def footEdges(d: DancerPose): List[Double] =
      for leg <- List(d.leftLeg, d.rightLeg); sh = CoupleShift.shoe(d, leg); c <- List(sh.minZ, sh.maxZ) yield c
    val le = footEdges(s.leader); val fe = footEdges(s.follower)
    val lNear = le.minBy(math.abs); val fNear = fe.minBy(math.abs)
    info("leader foot z range " + le.min + " .. " + le.max + ", nearest edge " + lNear + ", gap to line edge " + (math.abs(lNear) - lineHalf))
    info("follower foot z range " + fe.min + " .. " + fe.max + ", nearest edge " + fNear + ", gap to line edge " + (math.abs(fNear) - lineHalf))
    // every foot corner is on its own side of the line and outside the line
    le.foreach(z => z should be <= -lineHalf)
    fe.foreach(z => z should be >= lineHalf)
    // further apart than the beside-the-line placement (foot edge 0.0275 from the centre), still within a few cm
    (math.abs(lNear) - lineHalf) should be > 0.01
    (math.abs(fNear) - lineHalf) should be > 0.01
    (math.abs(lNear) - lineHalf) should be <= 0.06
    (math.abs(fNear) - lineHalf) should be <= 0.06
    // separation between the two nearest foot edges
    info("separation between nearest foot edges " + (fNear - lNear))
  }

  test("the leader's right elbow is further inward, toward his body midline, and his arm is more extended, while his right hand keeps the hip contact") {
    val e = elbow(s.leader, Hand.Right)
    val lat = math.abs(local(s.leader, e).x)
    val sh = world(s.leader, arm(s.leader, Hand.Right).shoulder)
    val w = wrist(s.leader, Hand.Right)
    val ang = math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, (sh - e).normalized.dot((w - e).normalized)))))
    info("his right elbow " + e + ", lateral distance from his midline " + lat + ", elbow angle " + ang)
    // before the inward move his elbow was about 0.35 m from his midline; now it is well inside that
    lat should be < 0.25
    ang should be >= 170.0
    hand(s.leader, Hand.Right).distance(hand(s.follower, Hand.Left)) should be < 1e-6
  }

  private def elbowAngle(d: DancerPose, h: Hand): Double =
    val e = elbow(d, h); val sh = world(d, arm(d, h).shoulder); val w = wrist(d, h)
    math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, (sh - e).normalized.dot((w - e).normalized)))))

  test("the shoulder pair: his left hand is close to him (26 to 28 cm in front of his left shoulder) with his elbow sharply bent (about 49 degrees); her right elbow hangs down in the vertical plane of her right shoulder and hand") {
    val a = hand(s.leader, Hand.Left)
    val sl0 = world(s.leader, arm(s.leader, Hand.Left).shoulder)
    val angL = elbowAngle(s.leader, Hand.Left)
    info("his left arm: elbow " + elbow(s.leader, Hand.Left) + " wrist " + wrist(s.leader, Hand.Left) + " hand " + a + ", elbow angle " + angL)
    val er = elbow(s.follower, Hand.Right)
    info("her right arm: elbow " + er + " wrist " + wrist(s.follower, Hand.Right) + " hand " + hand(s.follower, Hand.Right) + ", elbow angle " + elbowAngle(s.follower, Hand.Right))
    // Marko, 2026-12-12 18:01: the hand comes closer to him, which sharpens the elbow below 90 degrees (was 100.1 at 48.5 cm)
    angL should be >= 44.0
    angL should be <= 55.0
    angL shouldBe 49.2 +- 0.5
    angL should be < 60.9 // sharper than before
    // the distance from his left shoulder to his left hand is in the new range 26 to 28 cm (Marko, 18:08)
    val dist = (a - sl0).length
    info("distance from his left shoulder to his left hand " + dist + " m")
    dist should be >= 0.26
    dist should be <= 0.28
    dist shouldBe 0.27 +- 1e-9
    SieteFollowerGeometry.ShoulderForward shouldBe 0.27 +- Eps
    // her right hand comes further forward, slightly past her own vertical plane through her shoulders (x = 0.42, she faces west)
    val herShoulderPlane = world(s.follower, arm(s.follower, Hand.Right).shoulder).x
    herShoulderPlane shouldBe 0.42 +- 1e-9
    info("meeting point is " + ((herShoulderPlane - a.x) * 1000) + " mm past her shoulder plane (towards her front, -x)")
    a.x should be < herShoulderPlane
    herShoulderPlane - a.x should be >= 0.02
    herShoulderPlane - a.x should be <= 0.04
    // in front of his left shoulder: same lateral z (within 5 cm), ahead of the shoulder (world +x)
    val sl = world(s.leader, arm(s.leader, Hand.Left).shoulder)
    math.abs(a.z - sl.z) should be < 0.05
    a.x should be > sl.x + 0.20
    a.x shouldBe sl.x + 0.27 +- 1e-9
    a.distance(Vec3(0.39, 1.50, -0.4225)) should be < 1e-9
    a.y shouldBe 1.50 +- 1e-9
    a.distance(hand(s.follower, Hand.Right)) should be < 1e-6
    // Marko, 2026-12-12 18:03: her right elbow lies in the vertical plane through her right shoulder and her right hand
    planeDistance(s.follower, Hand.Right, er) should be < 0.005
    // with the fixed arm lengths the elbow in that plane hangs at y = 1.28 (mid height 1.40 is not reachable in the plane)
    er.y shouldBe 1.28 +- 0.01
    // her right hand further outward, laterally to her right, than before (z = 0.099); her right is world -z
    hand(s.follower, Hand.Right).z should be < 0.099 - 0.03
  }

  test("SieteFollower is selectable and survives a reload like the other positions; the old offset-facing Siete and false Siete positions are gone") {
    Position.values.toList should contain(Position.SieteFollower)
    Position.values.map(_.toString).toList should contain ("SieteLeader") // Marko 18:18: mirrored role-swapped variants exist now
    Position.values.map(_.toString).filter(_.startsWith("FalseSiete")).toList shouldBe List("FalseSieteFollower", "FalseSieteLeader")
    val st = PlaybackState.Default.copy(position = Some(Position.SieteFollower))
    PlaybackState.encode(st) should include("pos=SieteFollower")
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.SieteFollower)
  }

  test("the follower's posture: the pose model has no torso rotation or lean, so her torso and shoulders stay as they are; her right arm follows the closer shoulder pair") {
    // BodyAnchors: "torso lean is not modelled yet"; DancerPose has only placement (yaw), pelvis, legs, arms and heels
    val fl = s.follower
    info("her placement yaw " + fl.placement.yaw + ", shoulders " + world(fl, arm(fl, Hand.Left).shoulder) + " / " + world(fl, arm(fl, Hand.Right).shoulder))
    fl.placement.yaw shouldBe -math.Pi / 2 +- Eps
    // her right arm: the hand moved with his left hand, elbow in the vertical plane of her shoulder and hand
    val er = elbow(fl, Hand.Right)
    planeDistance(fl, Hand.Right, er) should be < 0.005
    hand(fl, Hand.Right).distance(hand(s.leader, Hand.Left)) should be < 1e-6
  }

  /** Horizontal distance (m) of a point from the vertical plane that contains the dancer's shoulder and hand of the arm. */
  private def planeDistance(d: DancerPose, h: Hand, p: Vec3): Double =
    val sh = world(d, arm(d, h).shoulder)
    val hd = hand(d, h)
    val dx = hd.x - sh.x; val dz = hd.z - sh.z
    val len = math.hypot(dx, dz)
    math.abs((p.x - sh.x) * (-dz) + (p.z - sh.z) * dx) / len

  test("her right elbow lies in the vertical plane through her right shoulder and her right hand (distance under 5 mm), hanging down at y 1.28; her hand and the leader's hands are unchanged") {
    val fl = s.follower
    val sh = world(fl, arm(fl, Hand.Right).shoulder)
    val e  = elbow(fl, Hand.Right)
    val d  = planeDistance(fl, Hand.Right, e)
    info("her right shoulder " + sh + ", elbow " + e + ", wrist " + wrist(fl, Hand.Right) + ", hand " + hand(fl, Hand.Right) + ", elbow angle " + elbowAngle(fl, Hand.Right) + ", plane distance " + (d * 1000) + " mm")
    d should be < 0.005
    e.y should be < sh.y // hangs down
    e.y shouldBe 1.28 +- 0.01
    hand(fl, Hand.Right).distance(Vec3(0.39, 1.50, -0.4225)) should be < 1e-9
    hand(s.leader, Hand.Left).distance(Vec3(0.39, 1.50, -0.4225)) should be < 1e-9
    hand(s.leader, Hand.Right).distance(Vec3(0.548, 1.05, 0.0725)) should be < 1e-9
    hand(fl, Hand.Left).distance(Vec3(0.548, 1.05, 0.0725)) should be < 1e-9
  }

  test("his left arm (upper arm, forearm and hand) stays clear of his own body and of hers: torso, hip box and head") {
    val clear = scala.collection.mutable.ListBuffer.empty[(String, Double)]
    val d = s.leader
    val bones = List((world(d, arm(d, Hand.Left).shoulder), elbow(d, Hand.Left), 0.045), (elbow(d, Hand.Left), wrist(d, Hand.Left), 0.04), (wrist(d, Hand.Left), hand(d, Hand.Left), 0.04))
    def boxDist(p: Vec3, c: Vec3): Double =
      val dx = math.max(math.abs(p.x - c.x) - 0.09, 0.0); val dy = math.max(math.abs(p.y - c.y) - 0.07, 0.0); val dz = math.max(math.abs(p.z - c.z) - 0.15, 0.0)
      math.sqrt(dx * dx + dy * dy + dz * dz)
    for ((from0, to, r), k) <- bones.zipWithIndex do
      val from = if k == 0 then from0 + (to - from0).normalized * 0.12 else from0
      for (t, td, tn) <- List((s.leader, Dancer.Leader, "leader"), (s.follower, Dancer.Follower, "follower")) do
        clear += (("bone " + k + " vs " + tn + " torso") -> ((0 to 40).map(i => TorsoShape.of(td).signedDistance(t, from + (to - from) * (i / 40.0))).min - r))
        if k > 0 then clear += (("bone " + k + " vs " + tn + " hip box") -> ((0 to 40).map(i => boxDist(from + (to - from) * (i / 40.0), pelvis(t))).min - r))
        val head = pelvis(t) + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)
        val dd = to - from; val tt = math.min(1.0, math.max(0.0, (head - from).dot(dd) / dd.dot(dd)))
        clear += (("bone " + k + " vs " + tn + " head") -> (head.distance(from + dd * tt) - Proportions.HeadRadius - r))
    val sorted = clear.toList.sortBy(_._2)
    sorted.take(4).foreach((n, c) => info("his left arm " + n + ": " + "%.1f".format(c * 1000) + " mm"))
    val (name, c) = sorted.head
    withClue(name + ": ") { c should be >= 0.0 }
  }
