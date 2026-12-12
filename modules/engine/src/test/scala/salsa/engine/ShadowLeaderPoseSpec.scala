package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import EmbraceMeasure.*

/** Shadow Leader (Marko, 2026-12-12): Shadow Follower with the roles swapped. Both dancers still face east (+x) on the
  * yellow line; he stands in front, she behind him, her chest against his back. His feet stand in the grid box directly in
  * front of hers (one cell, 0.24 m, ahead), symmetric about the yellow line. Same-side pairs (his right with her right, his
  * left with her left), his hands only slightly in front of his frontal plane, his elbows bent as in Sweetheart.
  * Everything is derived from Shadow Follower (ShadowPairGeometry with the other dancer in front).
  */
class ShadowLeaderPoseSpec extends AnyFunSuite with Matchers:
  private val s   = StaticPose.of(Position.ShadowLeader)
  private val sf  = StaticPose.of(Position.ShadowFollower)
  private val sw  = StaticPose.of(Position.Sweetheart)
  private val l   = s.leader
  private val f   = s.follower
  private val Eps = 1e-9

  private def shoes(d: DancerPose) = List(d.leftLeg, d.rightLeg).map(CoupleShift.shoe(d, _))
  private def forward(d: DancerPose, p: Vec3): Double = Vec3.toLocal(d.placement, p).z - d.pelvis.z
  private val armNames: List[(String, Dancer, Hand)] =
    List(("L.left", Dancer.Leader, Hand.Left), ("L.right", Dancer.Leader, Hand.Right), ("F.left", Dancer.Follower, Hand.Left), ("F.right", Dancer.Follower, Hand.Right))
  private def elbowAngle(d: DancerPose, h: Hand): Double =
    val e = elbow(d, h)
    val a = (shoulder(d, h) - e).normalized
    val b = (hand(d, h) - e).normalized
    math.toDegrees(math.acos(math.max(-1.0, math.min(1.0, a.dot(b)))))
  private val SocketSlack = 0.010

  test("both dancers face east on the yellow line, he one grid cell (0.24 m) in front of her, Parallel footwork, no foot offsets") {
    Position.ShadowLeader.placement(Dancer.Follower).anchor shouldBe Vec2(Position.CuddleAnchorX, 0)
    Position.ShadowLeader.placement(Dancer.Leader).anchor shouldBe Vec2(Position.CuddleAnchorX + 0.24, 0)
    Position.ShadowLeaderAhead shouldBe Position.ShadowFollowerAhead
    Dancer.values.foreach { d =>
      Position.ShadowLeader.placement(d).yaw shouldBe math.Pi / 2
      Position.ShadowLeader.footOffset(d) shouldBe Vec2.Zero
    }
    Position.ShadowLeader.followerRule shouldBe FollowerRule.Parallel
    Position.ShadowLeader.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    CoupleShift.offset(Position.ShadowLeader) shouldBe Vec2.Zero
  }

  test("his feet sit exactly in the grid box directly in front of hers (the next cell forward, same lateral span), symmetric about the yellow line") {
    shoes(f).foreach { sh => sh.minX shouldBe 0.0 +- 1e-9; sh.maxX shouldBe 0.24 +- 1e-9 }
    shoes(l).foreach { sh => sh.minX shouldBe 0.24 +- 1e-9; sh.maxX shouldBe 0.48 +- 1e-9 }
    shoes(l).map(_.minZ).min shouldBe shoes(f).map(_.minZ).min +- 1e-9
    shoes(l).map(_.maxZ).max shouldBe shoes(f).map(_.maxZ).max +- 1e-9
    for d <- List(l, f) do
      world(d, d.leftLeg.ankle).z shouldBe -world(d, d.rightLeg.ankle).z +- Eps
      world(d, d.rightLeg.ankle).z shouldBe 0.11 +- Eps
      shoes(d).map(_.minZ).min shouldBe -shoes(d).map(_.maxZ).max +- Eps
    pelvis(l).z shouldBe 0.0 +- Eps
    pelvis(f).z shouldBe 0.0 +- Eps
    info("his shoes x " + shoes(l).map(x => (x.minX, x.maxX)) + ", hers " + shoes(f).map(x => (x.minX, x.maxX)) + "; lateral span z " + shoes(l).map(_.minZ).min + " .. " + shoes(l).map(_.maxZ).max)
  }

  test("chest contact: her chest to his back, both oval torsos on the line; the grid cell makes the gap 20 mm (reported)") {
    val chest = (0 until 7200).map { i =>
      val t = i * 2 * math.Pi / 7200
      val p = pelvis(f) + Vec3(TorsoShape.Follower.halfDepth * math.cos(t), 0.30, TorsoShape.Follower.halfWidth * math.sin(t))
      val q = pelvis(l) + Vec3(TorsoShape.Leader.halfDepth * math.cos(t), 0.30, TorsoShape.Leader.halfWidth * math.sin(t))
      math.min(TorsoShape.Leader.signedDistance(l, p), TorsoShape.Follower.signedDistance(f, q))
    }.min
    val gap = (pelvis(l).x - TorsoShape.Leader.halfDepth) - (pelvis(f).x + TorsoShape.Follower.halfDepth)
    gap shouldBe 0.020 +- 1e-9
    chest should be > 0.0
    chest shouldBe 0.020 +- 0.001
    info("chest gap " + "%.2f".format(chest * 1000) + " mm (his back to her chest along x: " + "%.1f".format(gap * 1000) + " mm)")
  }

  test("same-side pairs, gap 0: his right with her right, his left with her left; at his shoulder height; mirror images about the line") {
    val right = hand(l, Hand.Right)
    val left  = hand(l, Hand.Left)
    hand(f, Hand.Right).distance(right) should be < 1e-6
    hand(f, Hand.Left).distance(left) should be < 1e-6
    hand(l, Hand.Right).distance(hand(f, Hand.Left)) should be > 0.5
    right.z shouldBe -left.z +- 1e-9
    right.x shouldBe left.x +- 1e-9
    right.y shouldBe shoulder(l, Hand.Right).y +- 1e-9
    right.y shouldBe shoulder(f, Hand.Right).y +- 1e-9
    right.z should be > TorsoShape.Leader.halfWidth + 0.04
    info("right pair meets at " + right + ", left pair at " + left)
  }

  test("his hands are slightly in front of his frontal plane (through his shoulder joints): 5 cm") {
    for h <- Hand.values do
      val fwd = hand(l, h).x - shoulder(l, h).x
      fwd shouldBe ShadowLeaderGeometry.HandForward +- 1e-9
      fwd shouldBe 0.05 +- 1e-9
      forward(l, hand(l, h)) should be > 0.0
      info(h.toString + " hand is " + "%.1f".format(fwd * 1000) + " mm in front of his frontal plane")
  }

  test("the same as Shadow Follower with the roles swapped: the meeting points, the front dancer's reach and elbow angle, the rear dancer's elbows") {
    for h <- Hand.values do
      hand(l, h).distance(hand(sf.follower, h)) should be < 1e-9
      hand(f, h).distance(hand(sf.leader, h)) should be < 1e-9
      // his reach is Sweetheart's follower reach: his elbows bent as hers are in Sweetheart
      hand(l, h).distance(shoulder(l, h)) shouldBe hand(sw.follower, h).distance(shoulder(sw.follower, h)) +- 1e-6
      elbowAngle(l, h) shouldBe elbowAngle(sw.follower, h) +- 0.5
      elbow(l, h).distance(elbow(sf.follower, h)) should be < 1e-6
      elbow(f, h).distance(elbow(sf.leader, h)) should be < 1e-6
      info("his " + h + " elbow angle " + "%.1f".format(elbowAngle(l, h)) + " deg (Sweetheart follower " + "%.1f".format(elbowAngle(sw.follower, h)) + " deg), elbow " + elbow(l, h) +
        "; her " + h + " elbow angle " + "%.1f".format(elbowAngle(f, h)) + " deg, elbow " + elbow(f, h))
    elbow(l, Hand.Left).z shouldBe -elbow(l, Hand.Right).z +- 1e-9
    elbow(f, Hand.Left).z shouldBe -elbow(f, Hand.Right).z +- 1e-9
    elbow(l, Hand.Right).y should be < shoulder(l, Hand.Right).y - 0.2
  }

  test("all four arms are reached by the IK; the elbows and wrists are printed") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      arm(dp, h).status shouldBe IKStatus.Reached
      (hand(dp, h) - shoulder(dp, h)).length should be < ArmProportions.Reach
      info(n + ": shoulder " + shoulder(dp, h) + " elbow " + elbow(dp, h) + " wrist " + wrist(dp, h) + " hand " + hand(dp, h))
  }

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

  test("Shadow Leader is chosen and restored like Sweetheart: in Position.values, saved in the URL state, with its own pair geometry") {
    Position.values.toList should contain(Position.ShadowLeader)
    val st = PlaybackState.Default.copy(position = Some(Position.ShadowLeader))
    PlaybackState.encode(st) should include("pos=ShadowLeader")
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.ShadowLeader)
    PairGeometry.of(Position.ShadowLeader) shouldBe Some(ShadowLeaderGeometry)
  }

  test("the BasicStep can be started from Shadow Leader; the pairs stay joined (0 cm) on every beat while stepping (reported, not tuned)") {
    val player = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.ShadowLeader).fold(e => fail(e.toString), identity)
    for b <- (0 until 16).map(_ / 2.0) do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        hand(sc.leader, Hand.Left).distance(hand(sc.follower, Hand.Left)) should be < 1e-6
        hand(sc.leader, Hand.Right).distance(hand(sc.follower, Hand.Right)) should be < 1e-6
      }
  }
