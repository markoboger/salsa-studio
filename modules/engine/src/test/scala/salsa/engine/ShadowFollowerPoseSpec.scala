package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import EmbraceMeasure.*

/** Shadow Follower (Marko, 2026-12-12): both dancers face east on the yellow line, she directly in front of him, her back to
  * his chest. Her feet stand in the grid box directly in front of his (one cell, 0.24 m, ahead), symmetric about the yellow
  * line. The hand pairs are the same side (his right with her right, his left with her left), at her sides, her hands only
  * slightly in front of her frontal plane (the plane through her shoulder joints), her elbows bent as in Sweetheart.
  */
class ShadowFollowerPoseSpec extends AnyFunSuite with Matchers:
  private val s   = StaticPose.of(Position.ShadowFollower)
  private val sw  = StaticPose.of(Position.Sweetheart)
  private val l   = s.leader
  private val f   = s.follower
  private val Eps = 1e-9

  private def shoes(d: DancerPose) = List(d.leftLeg, d.rightLeg).map(CoupleShift.shoe(d, _))
  private def herForward(d: DancerPose, p: Vec3): Double = Vec3.toLocal(d.placement, p).z - d.pelvis.z
  private val armNames: List[(String, Dancer, Hand)] =
    List(("L.left", Dancer.Leader, Hand.Left), ("L.right", Dancer.Leader, Hand.Right), ("F.left", Dancer.Follower, Hand.Left), ("F.right", Dancer.Follower, Hand.Right))
  private def poseOf(sc: ScenePose, d: Dancer) = if d == Dancer.Leader then sc.leader else sc.follower
  /** Interior angle (degrees) of an elbow: between the upper arm and the forearm (elbow to hand). */
  private def elbowAngle(d: DancerPose, h: Hand): Double =
    val e = elbow(d, h)
    val a = (shoulder(d, h) - e).normalized
    val b = (hand(d, h) - e).normalized
    math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, a.dot(b)))))

  /** Sweetheart's accepted clearance limits (SweetheartPoseSpec): the shoulder sockets 10 mm. */
  private val SocketSlack = 0.010

  // ---------------- placement and feet ----------------

  test("both dancers stand on the yellow line facing east, she one grid cell (0.24 m) in front of him, Parallel footwork, no foot offsets") {
    Position.ShadowFollower.placement(Dancer.Leader).anchor shouldBe Vec2(Position.CuddleAnchorX, 0)
    Position.ShadowFollower.placement(Dancer.Follower).anchor shouldBe Vec2(Position.CuddleAnchorX + 0.24, 0)
    Position.ShadowFollowerAhead shouldBe 0.24 +- Eps
    Dancer.values.foreach { d =>
      Position.ShadowFollower.placement(d).yaw shouldBe math.Pi / 2
      Position.ShadowFollower.footOffset(d) shouldBe Vec2.Zero
      Position.ShadowFollower.torsoShift(d) shouldBe 0.0
    }
    Position.ShadowFollower.followerRule shouldBe FollowerRule.Parallel
    CoupleShift.offset(Position.ShadowFollower) shouldBe Vec2.Zero
  }

  test("her feet sit exactly in the grid box directly in front of his: the same lateral cell, the next cell forward (+x), 0.24 m further") {
    val his = shoes(l)
    val her = shoes(f)
    // both shoes of a dancer fill the same column; his column is the grid cell x = 0 .. 0.24, hers 0.24 .. 0.48
    his.foreach { sh => sh.minX shouldBe 0.0 +- 1e-9; sh.maxX shouldBe 0.24 +- 1e-9 }
    her.foreach { sh => sh.minX shouldBe 0.24 +- 1e-9; sh.maxX shouldBe 0.48 +- 1e-9 }
    // the same lateral extent: her feet and his feet are on the same side-to-side span (both centred on the line)
    (her.map(_.minZ).min) shouldBe (his.map(_.minZ).min) +- 1e-9
    (her.map(_.maxZ).max) shouldBe (his.map(_.maxZ).max) +- 1e-9
    info("his shoes x " + his.map(x => (x.minX, x.maxX)) + ", hers " + her.map(x => (x.minX, x.maxX)) + "; lateral span z " + her.map(_.minZ).min + " .. " + her.map(_.maxZ).max)
  }

  test("her feet are symmetric about the yellow line: her foot z values are equal and opposite (so are his)") {
    for d <- List(l, f) do
      world(d, d.leftLeg.ankle).z shouldBe -world(d, d.rightLeg.ankle).z +- Eps
      world(d, d.leftLeg.ankle).z shouldBe -0.11 +- Eps
      world(d, d.rightLeg.ankle).z shouldBe 0.11 +- Eps
      world(d, d.leftLeg.ankle).x shouldBe world(d, d.rightLeg.ankle).x +- Eps
      shoes(d).map(_.minZ).min shouldBe -shoes(d).map(_.maxZ).max +- Eps
    pelvis(f).z shouldBe 0.0 +- Eps
    pelvis(l).z shouldBe 0.0 +- Eps
  }

  test("her pelvis is on his centre line, one cell in front; same stance and posture as Cuddle/Sweetheart (feet, legs, heels, weight)") {
    (pelvis(f).x - pelvis(l).x) shouldBe 0.24 +- Eps
    (pelvis(f).z - pelvis(l).z) shouldBe 0.0 +- Eps
    val c = sw.follower
    // the same stance (ankles, hips, heights); only the knees differ, as Sweetheart's feet are shifted towards the line
    f.leftLeg.ankle.distance(c.leftLeg.ankle.copy(x = Timeline.HalfStance)) should be < 1e-9
    f.rightLeg.ankle.distance(c.rightLeg.ankle.copy(x = -Timeline.HalfStance)) should be < 1e-9
    f.leftLeg.hip.distance(c.leftLeg.hip) should be < 1e-9
    f.weightOnRight shouldBe c.weightOnRight
    f.heels shouldBe c.heels
  }

  // ---------------- chest contact ----------------

  test("chest contact: her back to his chest, both oval torsos on the line; the grid cell makes the gap 20 mm (reported)") {
    // the ovals: his half depth 0.115 + her half depth 0.105 = 0.22 m touch; the feet cell puts the torso centres 0.24 apart
    val chest = (0 until 7200).map { i =>
      val t = i * 2 * math.Pi / 7200
      val p = pelvis(f) + Vec3(TorsoShape.Follower.halfDepth * math.cos(t), 0.30, TorsoShape.Follower.halfWidth * math.sin(t))
      val q = pelvis(l) + Vec3(TorsoShape.Leader.halfDepth * math.cos(t), 0.30, TorsoShape.Leader.halfWidth * math.sin(t))
      math.min(TorsoShape.Leader.signedDistance(l, p), TorsoShape.Follower.signedDistance(f, q))
    }.min
    val gap = (pelvis(f).x - TorsoShape.Follower.halfDepth) - (pelvis(l).x + TorsoShape.Leader.halfDepth)
    gap shouldBe 0.020 +- 1e-9
    chest should be > 0.0
    chest shouldBe 0.020 +- 0.001
    info("chest gap " + "%.2f".format(chest * 1000) + " mm (back of her oval to the front of his, along x: " + "%.1f".format(gap * 1000) + " mm)")
  }

  // ---------------- the hand pairs ----------------

  test("same-side pairs: his right with her right, his left with her left, gap 0; the pairs are mirror images about the yellow line, at shoulder height") {
    val right = hand(l, Hand.Right)
    val left  = hand(l, Hand.Left)
    hand(f, Hand.Right).distance(right) should be < 1e-6
    hand(f, Hand.Left).distance(left) should be < 1e-6
    hand(l, Hand.Right).distance(hand(f, Hand.Left)) should be > 0.5 // not crossed
    hand(l, Hand.Left).distance(hand(f, Hand.Right)) should be > 0.5
    Position.ShadowFollower.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    Position.ShadowFollower.crossingOrder shouldBe None
    right.z should be > 0.0 // her right is +z (she faces east)
    left.z should be < 0.0
    right.z shouldBe -left.z +- 1e-9
    right.x shouldBe left.x +- 1e-9
    right.y shouldBe shoulder(f, Hand.Right).y +- 1e-9
    right.y shouldBe shoulder(l, Hand.Right).y +- 1e-9
    // each is in her own side of the body: outside her torso, beyond her shoulder joint
    right.z should be > TorsoShape.Follower.halfWidth + 0.04
    info("right pair meets at " + right + ", left pair at " + left)
  }

  test("her hands are slightly in front of her frontal plane (through her shoulder joints): HandForward = 5 cm, behind the front surface of her torso") {
    for h <- Hand.values do
      val fwd = hand(f, h).x - shoulder(f, h).x
      fwd shouldBe ShadowFollowerGeometry.HandForward +- 1e-9
      fwd shouldBe 0.05 +- 1e-9
      fwd should be > 0.0
      herForward(f, hand(f, h)) should be > 0.0 // in front of her pelvis' plane too
      info(h.toString + " hand is " + "%.1f".format(fwd * 1000) + " mm in front of her frontal plane (" + "%.1f".format(herForward(f, hand(f, h)) * 1000) + " mm ahead of her pelvis)")
  }

  test("her elbows are bent as in Sweetheart: the same shoulder-to-hand reach, the same elbow angle, mirror images of each other") {
    for h <- Hand.values do
      val reach   = hand(f, h).distance(shoulder(f, h))
      val swReach = EmbraceMeasure.hand(sw.follower, h).distance(EmbraceMeasure.shoulder(sw.follower, h))
      reach shouldBe swReach +- 1e-6
      elbowAngle(f, h) shouldBe elbowAngle(sw.follower, h) +- 0.5
      info("her " + h + " elbow angle " + "%.1f".format(elbowAngle(f, h)) + " deg (Sweetheart " + "%.1f".format(elbowAngle(sw.follower, h)) + " deg), elbow " + elbow(f, h))
    elbow(f, Hand.Left).z shouldBe -elbow(f, Hand.Right).z +- 1e-9
    elbow(f, Hand.Left).y shouldBe elbow(f, Hand.Right).y +- 1e-9
    elbow(f, Hand.Left).x shouldBe elbow(f, Hand.Right).x +- 1e-9
    elbow(f, Hand.Right).y should be < shoulder(f, Hand.Right).y - 0.2 // the elbows hang below the hands
    // beside her torso, clear of it
    TorsoShape.Follower.signedDistance(f, elbow(f, Hand.Right)) should be > 0.04
  }

  test("his elbows: mirror images, hanging beside and in front of him, outside both torsos") {
    elbow(l, Hand.Left).z shouldBe -elbow(l, Hand.Right).z +- 1e-9
    elbow(l, Hand.Left).y shouldBe elbow(l, Hand.Right).y +- 1e-9
    elbow(l, Hand.Right).y should be < shoulder(l, Hand.Right).y - 0.15
    for h <- Hand.values do
      TorsoShape.Leader.signedDistance(l, elbow(l, h)) should be > 0.04
      TorsoShape.Follower.signedDistance(f, elbow(l, h)) should be > 0.04
      info("his " + h + " elbow angle " + "%.1f".format(elbowAngle(l, h)) + " deg, elbow " + elbow(l, h))
  }

  test("all four arms are reached by the IK, within the arm's length; the elbows and wrists are printed") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      arm(dp, h).status shouldBe IKStatus.Reached
      (hand(dp, h) - shoulder(dp, h)).length should be < ArmProportions.Reach
      info(n + ": shoulder " + shoulder(dp, h) + " elbow " + elbow(dp, h) + " wrist " + wrist(dp, h) + " hand " + hand(dp, h))
  }

  test("a chosen hand plane does not move the pairs' lateral placement or the bodies (the pairs are fixed at her sides at shoulder height)") {
    s.adjustments shouldBe Nil
    StaticPose.of(Position.ShadowFollower, HandPlanes.Auto) shouldBe s
  }

  // ---------------- clipping ----------------

  test("static clipping within Sweetheart's tolerance (socket 10 mm): every arm clear of both torsos, hip boxes and heads; the arms apart") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      for (body, clear) <- bodyClearances(l, f, d, arm(dp, h)) do
        info(n + " vs " + body + ": " + "%.1f".format(clear * 1000) + " mm")
        withClue(n + " vs " + body + ": ") { clear should be >= -SocketSlack }
    armArm(l, Hand.Left, f, Hand.Right) should be >= 0.0
    armArm(l, Hand.Right, f, Hand.Left) should be >= 0.0
    armArm(l, Hand.Left, l, Hand.Right) should be >= 0.0
    armArm(f, Hand.Left, f, Hand.Right) should be >= 0.0
  }

  // ---------------- selectable like Sweetheart ----------------

  test("Shadow Follower is chosen and restored like Sweetheart: in the dropdown list (Position.values) and saved in the URL state") {
    Position.values.toList should contain(Position.ShadowFollower)
    val st = PlaybackState.Default.copy(position = Some(Position.ShadowFollower))
    PlaybackState.encode(st) should include("pos=ShadowFollower")
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.ShadowFollower)
    PairGeometry.of(Position.ShadowFollower) shouldBe Some(ShadowFollowerGeometry)
  }

  // ---------------- the BasicStep danced from Shadow Follower ----------------

  test("the BasicStep can be started from Shadow Follower; the pairs stay joined (0 cm) on every beat while stepping (reported, not tuned)") {
    val player = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.ShadowFollower).fold(e => fail(e.toString), identity)
    for b <- (0 until 16).map(_ / 2.0) do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        hand(sc.leader, Hand.Left).distance(hand(sc.follower, Hand.Left)) should be < 1e-6
        hand(sc.leader, Hand.Right).distance(hand(sc.follower, Hand.Right)) should be < 1e-6
      }
  }
