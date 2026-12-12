package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import EmbraceMeasure.*

/** Sweetheart: Cuddle's bodies and feet (side by side, both facing east, the follower on the leader's right and half
  * a foot ahead, oval torsos touching, hips overlapping 2.3 cm, the feet crossing the yellow line by 5 cm), but both
  * hand pairs touch laterally at the follower's sides at her shoulder height, in front of her: his right hand with her
  * right hand on her right side, his left hand with her left hand on her left side (SweetheartGeometry).
  *
  * Marko's decisions of 2026-12-12: her hands stay in front of her torso (a hard constraint); her elbows are about 5 cm
  * further out from her torso than before; his right elbow is about 6 cm lower than the first solution; her hands
  * 5 cm further back than the first solution (0.30 m in front of her pelvis).
  */
class SweetheartPoseSpec extends AnyFunSuite with Matchers:
  private val s  = StaticPose.of(Position.Sweetheart)
  private val c  = StaticPose.of(Position.Cuddle)
  private val l  = s.leader
  private val f  = s.follower
  private val Eps = 1e-9

  private def shoes(d: DancerPose) = List(d.leftLeg, d.rightLeg).map(CoupleShift.shoe(d, _))
  /** Local forward distance (m) of a world point in front of the follower's pelvis (her local z). */
  private def herForward(d: DancerPose, p: Vec3): Double = Vec3.toLocal(d.placement, p).z - d.pelvis.z
  /** Distance (m) of a world point from her centre line (her local x, positive to her left). */
  private def herSide(d: DancerPose, p: Vec3): Double = math.abs(Vec3.toLocal(d.placement, p).x - d.pelvis.x)
  private val armNames: List[(String, Dancer, Hand)] =
    List(("L.left", Dancer.Leader, Hand.Left), ("L.right", Dancer.Leader, Hand.Right), ("F.left", Dancer.Follower, Hand.Left), ("F.right", Dancer.Follower, Hand.Right))
  private def poseOf(sc: ScenePose, d: Dancer) = if d == Dancer.Leader then sc.leader else sc.follower

  /** Cuddle's own accepted limits (CuddlePoseSpec): a bone sinking into a body at most this much in the static pose / stepping. */
  private val SocketSlack      = 0.010 // the shoulder sockets: the IK arms start 2 cm inside the partner's chest (Cuddle: 10 mm)
  private val StaticSinkLimit  = 0.050 // Cuddle: her forearm in her belly (limit 50 mm); here his right upper arm in her shoulder region
  private val SteppingSinkLimit = 0.080 // Cuddle: the sink limit while stepping
  private val FrontMargin      = 0.0

  // ---------------- identical to Cuddle: bodies, feet, shoulders ----------------

  test("the positions are the same: placement, foot offsets, torso shift and couple shift equal Cuddle's, by reference") {
    for d <- Dancer.values do
      Position.Sweetheart.placement(d) shouldBe Position.Cuddle.placement(d)
      Position.Sweetheart.footOffset(d) shouldBe Position.Cuddle.footOffset(d)
      Position.Sweetheart.torsoShift(d) shouldBe Position.Cuddle.torsoShift(d)
      StaticPose.footPose(Position.Sweetheart, d) shouldBe StaticPose.footPose(Position.Cuddle, d)
    CoupleShift.offset(Position.Sweetheart) shouldBe CoupleShift.offset(Position.Cuddle)
    Position.Sweetheart.followerRule shouldBe Position.Cuddle.followerRule
    Position.Sweetheart.followerRule shouldBe FollowerRule.Parallel
  }

  test("the bodies and feet of the static pose are identical to Cuddle's: pelvis, legs, weight, heels, shoes, shoulder joints") {
    for (a, b) <- List((l, c.leader), (f, c.follower)) do
      a.placement shouldBe b.placement
      a.pelvis shouldBe b.pelvis
      a.leftLeg shouldBe b.leftLeg
      a.rightLeg shouldBe b.rightLeg
      a.weightOnRight shouldBe b.weightOnRight
      a.heels shouldBe b.heels
      shoes(a) shouldBe shoes(b)
      for h <- Hand.values do BodyAnchors.shoulderWorld(a, h) shouldBe BodyAnchors.shoulderWorld(b, h)
  }

  test("the same torso spacing and offsets as Cuddle: ovals touching (chest gap 0), hips overlapping 2.3 cm, follower 0.12 m ahead, feet crossing 5 cm") {
    TorsoShape.Follower.halfWidth shouldBe 0.155 +- Eps
    TorsoShape.Follower.halfDepth shouldBe 0.105 +- Eps
    TorsoShape.Leader.halfWidth shouldBe 0.175 +- Eps
    TorsoShape.Leader.halfDepth shouldBe 0.115 +- Eps
    (pelvis(f).z - pelvis(l).z) shouldBe Position.CuddleTorsoDistance +- 1e-9
    (pelvis(f).z - pelvis(l).z) shouldBe 0.277 +- 1e-9
    (pelvis(f).x - pelvis(l).x) shouldBe 0.12 +- 1e-9
    (shoes(f).map(_.minX).min - shoes(l).map(_.minX).min) shouldBe 0.12 +- 1e-9
    val chest = (0 until 7200).map { i =>
      val t = i * 2 * math.Pi / 7200
      val p = pelvis(f) + Vec3(TorsoShape.Follower.halfDepth * math.cos(t), 0.30, TorsoShape.Follower.halfWidth * math.sin(t))
      val q = pelvis(l) + Vec3(TorsoShape.Leader.halfDepth * math.cos(t), 0.30, TorsoShape.Leader.halfWidth * math.sin(t))
      math.min(TorsoShape.Leader.signedDistance(l, p), TorsoShape.Follower.signedDistance(f, q))
    }.min
    chest shouldBe 0.0 +- 0.0005
    val hipGap = (pelvis(f).z - HipBox.z) - (pelvis(l).z + HipBox.z)
    hipGap shouldBe -0.023 +- 1e-9
    Position.CuddleHipOverlap shouldBe 0.023 +- 1e-9
    world(l, l.rightLeg.ankle).z shouldBe Position.CuddleInnerAnkleCrossing +- 1e-9
    world(f, f.leftLeg.ankle).z shouldBe -Position.CuddleInnerAnkleCrossing +- 1e-9
    info("chest gap " + "%.2f".format(chest * 1000) + " mm, hip overlap " + "%.1f".format(-hipGap * 1000) + " mm")
  }

  // ---------------- the hand pairs ----------------

  test("both pairs touch (0 cm) at her sides at her shoulder height: his right with her right at (0.48, 1.50, 0.3585), his left with her left at (0.48, 1.50, -0.0815)") {
    val right = hand(l, Hand.Right)
    val left  = hand(l, Hand.Left)
    val gapR  = right.distance(hand(f, Hand.Right))
    val gapL  = left.distance(hand(f, Hand.Left))
    info("right pair meets at " + right + ", gap " + gapR + " m; left pair meets at " + left + ", gap " + gapL + " m")
    gapR should be < 1e-6
    gapL should be < 1e-6
    right.distance(Vec3(0.48, 1.50, 0.3585)) should be < 1e-9
    left.distance(Vec3(0.48, 1.50, -0.0815)) should be < 1e-9
    // at her shoulder height (her shoulder joints, which are as high as his)
    right.y shouldBe shoulder(f, Hand.Right).y +- 1e-9
    left.y shouldBe shoulder(f, Hand.Left).y +- 1e-9
    right.y shouldBe shoulder(l, Hand.Right).y +- 1e-9
    // symmetric about her centre line, the same distance in front of her pelvis, and at her sides: outside her torso
    (right.z - pelvis(f).z) shouldBe -(left.z - pelvis(f).z) +- 1e-9
    right.x shouldBe left.x +- 1e-9
    (right.x - pelvis(f).x) shouldBe SweetheartGeometry.HandAhead +- 1e-9
    SweetheartGeometry.HandAhead shouldBe 0.30 +- Eps
    herSide(f, right) should be > TorsoShape.Follower.halfWidth + 0.04
    herSide(f, left) should be > TorsoShape.Follower.halfWidth + 0.04
    right.z should be > pelvis(f).z // her right is +z (she faces east)
    left.z should be < pelvis(f).z
    // the hands are not Cuddle's: a chosen plane does not move them
    s.adjustments shouldBe Nil
    StaticPose.of(Position.Sweetheart, HandPlanes(Some(HandPlane.Chest), Some(HandPlane.Hip))) shouldBe s
  }

  test("her hands and wrists are IN FRONT of her torso (hard constraint): local z greater than the front surface, hands 30 cm and wrists 25 cm ahead of her pelvis") {
    val front = TorsoShape.Follower.halfDepth
    for h <- Hand.values do
      withClue(h.toString + " hand: ") { herForward(f, hand(f, h)) should be > front + FrontMargin }
      withClue(h.toString + " wrist: ") { herForward(f, wrist(f, h)) should be > front + 0.10 }
      herForward(f, hand(f, h)) shouldBe 0.30 +- 1e-9
    info("her wrists are " + "%.1f".format(herForward(f, wrist(f, Hand.Left)) * 1000) + " mm ahead of her pelvis, the front surface is at " + "%.0f".format(front * 1000) + " mm")
    // and not only the plane: the hands are outside the oval's outline in front of her (positive signed distance)
    for h <- Hand.values do
      TorsoShape.Follower.signedDistance(f, hand(f, h)) should be > 0.05
      TorsoShape.Follower.signedDistance(f, wrist(f, h)) should be > 0.05
  }

  test("her elbows hang down beside her, 5 cm further out than before (27 cm from her centre line, 11 cm outside her torso), in front of her shoulder line, mirror images of each other") {
    val el = elbow(f, Hand.Left)
    val er = elbow(f, Hand.Right)
    // before the adjustment the elbows were 21.65 cm from her centre line
    herSide(f, er) shouldBe (0.2165 + 0.05) +- 0.01
    herSide(f, el) shouldBe herSide(f, er) +- 1e-6
    herSide(f, er) should be > TorsoShape.Follower.halfWidth + 0.10
    herForward(f, el) shouldBe herForward(f, er) +- 1e-9
    el.y shouldBe er.y +- 1e-9
    el.y should be < shoulder(f, Hand.Left).y - 0.2 // the elbows hang below the hands
    // in front of her pelvis' plane and of her shoulder joints. NOT in front of her torso's front surface (0.105): with the hands only
    // 0.30 m ahead the elbow circle about the shoulder-hand line is centred 7.7 cm ahead of the shoulder. They are beside the torso, 11 cm clear of its side.
    herForward(f, er) should be > 0.05
    info("her elbows: local z " + "%.1f".format(herForward(f, er) * 1000) + " mm ahead of her pelvis (front surface " + "%.0f".format(TorsoShape.Follower.halfDepth * 1000) + " mm), " + "%.1f".format(herSide(f, er) * 1000) + " mm from her centre line")
    TorsoShape.Follower.signedDistance(f, er) should be > 0.05
    TorsoShape.Follower.signedDistance(f, el) should be > 0.05
  }

  test("his right elbow is lower than the first solution (1.607 m) by about 6 cm, behind and beside her shoulder; his left elbow hangs in front of his chest") {
    val e = elbow(l, Hand.Right)
    info("his right elbow " + e + ", wrist " + wrist(l, Hand.Right) + "; his left elbow " + elbow(l, Hand.Left) + ", wrist " + wrist(l, Hand.Left))
    (1.607 - e.y) should be >= 0.05
    (1.607 - e.y) should be <= 0.08
    e.y shouldBe 1.553 +- 0.005
    e.x should be < pelvis(f).x // behind her shoulder line: the arm goes around her
    elbow(l, Hand.Left).x should be > pelvis(l).x + TorsoShape.Leader.halfDepth // in front of his chest
    elbow(l, Hand.Left).z should be < pelvis(l).z + 0.1
  }

  test("all four arms are reached by the IK, within the arm's length") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      withClue(n) {
        arm(dp, h).status shouldBe IKStatus.Reached
        (hand(dp, h) - shoulder(dp, h)).length should be < ArmProportions.Reach
      }
  }

  test("the elbows and wrists of all four arms, printed") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      info(n + ": shoulder " + shoulder(dp, h) + " elbow " + elbow(dp, h) + " wrist " + wrist(dp, h) + " hand " + hand(dp, h))
  }

  // ---------------- clipping, static ----------------

  test("static clipping stays within Cuddle's bounds: every arm clear of heads, torsos and hip boxes (socket 10 mm), only his right upper arm sinks into her shoulder region (at most 50 mm)") {
    for (n, d, h) <- armNames do
      val dp = if d == Dancer.Leader then l else f
      val who = if d == Dancer.Leader then Dancer.Leader else Dancer.Follower
      for (body, clear) <- bodyClearances(l, f, who, arm(dp, h)) do
        info(n + " vs " + body + ": " + "%.1f".format(clear * 1000) + " mm")
        val limit = if n == "L.right" && body == "her torso" then -StaticSinkLimit else -SocketSlack
        withClue(n + " vs " + body + ": ") { clear should be >= limit }
    // arms against arms: the pairs touch at the hands only; the other combinations stay apart
    armArm(l, Hand.Left, f, Hand.Right) should be >= 0.0
    armArm(l, Hand.Right, f, Hand.Left) should be >= 0.0
    armArm(l, Hand.Left, l, Hand.Right) should be >= 0.0
    armArm(f, Hand.Left, f, Hand.Right) should be >= 0.0
  }

  // ---------------- the BasicStep danced from Sweetheart ----------------

  private val player   = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.Sweetheart).fold(e => fail(e.toString), identity)
  private val cuddlePl = PlayStart.player(BasicStep.figure(Position.Closed), Timing.On1, Position.Cuddle).fold(e => fail(e.toString), identity)
  private val beats: List[Double] = (0 until 16).map(_ / 2.0).toList

  test("while stepping the bodies and feet are identical to Cuddle's on every beat (the BasicStep as it is, parallel follower)") {
    for b <- beats do
      val a = player.poseAt(b)
      val k = cuddlePl.poseAt(b)
      withClue("beat " + b + ": ") {
        a.leader.copy(leftArm = None, rightArm = None) shouldBe k.leader.copy(leftArm = None, rightArm = None)
        a.follower.copy(leftArm = None, rightArm = None) shouldBe k.follower.copy(leftArm = None, rightArm = None)
      }
  }

  test("the pairs stay joined (0 cm) at her shoulder height and her hands/wrists stay in front of her torso on every beat of the step, all arms reached") {
    for b <- beats do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        for (n, d, h) <- armNames do arm(poseOf(sc, d), h).status shouldBe IKStatus.Reached
        hand(sc.leader, Hand.Left).distance(hand(sc.follower, Hand.Left)) should be < 1e-6
        hand(sc.leader, Hand.Right).distance(hand(sc.follower, Hand.Right)) should be < 1e-6
        for h <- Hand.values do
          hand(sc.follower, h).y shouldBe shoulder(sc.follower, h).y +- 1e-9
          (hand(sc.leader, h).x - pelvis(sc.follower).x) shouldBe SweetheartGeometry.HandAhead +- 1e-9
          herForward(sc.follower, hand(sc.follower, h)) should be > TorsoShape.Follower.halfDepth
          herForward(sc.follower, wrist(sc.follower, h)) should be > TorsoShape.Follower.halfDepth
          herForward(sc.follower, elbow(sc.follower, h)) should be > 0.05
      }
  }

  test("clipping while stepping stays within Cuddle's stepping bounds: nothing but his right upper arm sinks into her (at most 80 mm), everything else within the sway tolerance") {
    val worstSink = scala.collection.mutable.Map.empty[String, (Double, Double)]
    for b <- beats do
      val sc = player.poseAt(b)
      for (n, d, h) <- armNames do
        for (body, clear) <- bodyClearances(sc.leader, sc.follower, d, arm(poseOf(sc, d), h)) do
          val key = n + " vs " + body
          if clear < worstSink.get(key).map(_._1).getOrElse(Double.MaxValue) then worstSink(key) = (clear, b)
    for (key, (clear, b)) <- worstSink.toList.sortBy(_._2._1).take(6) do info(key + ": worst " + "%.1f".format(clear * 1000) + " mm at beat " + b)
    for (key, (clear, b)) <- worstSink do
      val limit = if key == "L.right vs her torso" || key == "L.right vs her head" then -SteppingSinkLimit else -StepSkin
      withClue("beat " + b + ", " + key + ": ") { clear should be >= limit }
  }
  private val StepSkin = 0.020

  test("the other arms never touch while stepping, except the two joined pairs at the hands") {
    for b <- beats do
      val sc = player.poseAt(b)
      withClue("beat " + b + ": ") {
        armArm(sc.leader, Hand.Left, sc.follower, Hand.Right) should be >= 0.0
        armArm(sc.leader, Hand.Right, sc.follower, Hand.Left) should be >= 0.0
        armArm(sc.leader, Hand.Left, sc.leader, Hand.Right) should be >= 0.0
        armArm(sc.follower, Hand.Left, sc.follower, Hand.Right) should be >= 0.0
      }
  }

  // ---------------- selectable like Cuddle ----------------

  test("Sweetheart is chosen and restored like Cuddle: in the dropdown list (Position.values), saved in the URL state, with the lateral hand holds") {
    Position.values.toList should contain(Position.Sweetheart)
    val st = PlaybackState.Default.copy(position = Some(Position.Sweetheart))
    PlaybackState.encode(st) should include("pos=Sweetheart")
    PlaybackState.decode(PlaybackState.encode(st)).flatMap(_.position) shouldBe Some(Position.Sweetheart)
    Position.Sweetheart.sweetheartEmbrace shouldBe true
    Position.Cuddle.sweetheartEmbrace shouldBe false
    Position.Sweetheart.cuddleEmbrace shouldBe false
    Position.Sweetheart.handholds shouldBe Set(HandHold.LeftLeft, HandHold.RightRight)
    Position.Sweetheart.crossingOrder shouldBe None
  }

