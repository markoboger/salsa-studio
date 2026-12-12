package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The Handhaltung (hand hold) choice drives the hands and arms of both dancers in Open: which hands are joined, where
  * the free hands rest, the over / under order of crossed arms, reach, and that nothing else changes.
  */
class HandHoldPoseSpec extends AnyFunSuite with Matchers:
  import HandHold.*

  private val base     = StaticPose.of(Position.Open)
  private def openFigure: Figure = figure("basic", Position.Open)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private def closedFigure: Figure = figure("basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private val Choices  = HandHoldChoice.Options.map(_._1)
  private def scene(h: HandHold) = StaticPose.of(Position.Open, HandPlanes.Auto, CoupleHeels.Flat, Some(h))
  private def armOf(p: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then p.leftArm else p.rightArm).get
  private def handWorld(p: DancerPose, h: Hand): Vec3 = Vec3.toWorld(p.placement, armOf(p, h).hand)

  /** The joined hand pairs of each option: (leader hand, follower hand). */
  private val Pairs: Map[HandHold, Set[(Hand, Hand)]] = Map(
    LeftRight         -> Set(Hand.Left  -> Hand.Right),
    RightLeft         -> Set(Hand.Right -> Hand.Left),
    RightRight        -> Set(Hand.Right -> Hand.Right),
    LeftLeft          -> Set(Hand.Left  -> Hand.Left),
    BothHands         -> Set(Hand.Left  -> Hand.Right, Hand.Right -> Hand.Left),
    CrossHandsRightUp -> Set(Hand.Right -> Hand.Right, Hand.Left  -> Hand.Left),
    CrossHandsLeftUp  -> Set(Hand.Right -> Hand.Right, Hand.Left  -> Hand.Left)
  )

  test("all seven options of the dropdown are covered") {
    Choices.toSet shouldBe Pairs.keySet
    Choices.size shouldBe 7
  }

  test("every option joins exactly the hands it names (first word the leader's hand, second the follower's)") {
    for h <- Choices do
      val pairs = HandHoldPose.holds(h).handholds.flatMap(_.pairs)
      withClue(h.toString) { pairs shouldBe Pairs(h) }
      HandHoldPose.connected(h) shouldBe Pairs(h).flatMap((l, f) => Set(HandRef(Dancer.Leader, l), HandRef(Dancer.Follower, f)))
  }

  test("the joined hands meet (within 1 cm) at a point between the partners; the other pairs do not touch") {
    for h <- Choices do
      val s = scene(h)
      for l <- List(Hand.Left, Hand.Right); f <- List(Hand.Left, Hand.Right) do
        val d = handWorld(s.leader, l).distance(handWorld(s.follower, f))
        if Pairs(h).contains(l -> f) then withClue(s"$h $l-$f") { d should be < 0.01 }
        else withClue(s"$h $l-$f") { d should be > 0.05 }
      // the meeting point lies between the two dancers (between their anchors along the slot), at waist to chest height
      for (l, f) <- Pairs(h) do
        val m = handWorld(s.leader, l)
        val (a, b) = (s.leader.placement.anchor.x, s.follower.placement.anchor.x)
        m.x should (be > math.min(a, b) and be < math.max(a, b))
        m.y should (be >= 1.0 and be <= 1.40)
  }

  test("BothHands is exactly the Open pose of before (both pairs joined on the Hip plane)") {
    val s = scene(BothHands)
    s.leader shouldBe base.leader
    s.follower shouldBe base.follower
  }

  test("the joined pairs of the plain holds are on the Hip plane like Open's default") {
    for h <- List(LeftRight, RightLeft, RightRight, LeftLeft, BothHands) do
      val s = scene(h)
      for (l, _) <- Pairs(h) do handWorld(s.leader, l).y shouldBe HandPlane.Hip.height +- 0.01
  }

  test("a free hand is in front of the dancer's own solar plexus, slightly towards its own side, outside the torso") {
    for h <- Choices; d <- List(Dancer.Leader, Dancer.Follower) do
      val s    = scene(h)
      val pose = s.dancer(d)
      val free = List(Hand.Left, Hand.Right).filterNot(hand => HandHoldPose.connected(h).contains(HandRef(d, hand)))
      for hand <- free do
        val a   = armOf(pose, hand)
        val rel = a.hand - pose.pelvis
        withClue(s"$h $d $hand") {
          rel.z shouldBe (TorsoShape.of(d).halfDepth + HandHoldPose.FreeHandClearance) +- 1e-6
          rel.x shouldBe (hand.lateralSign * HandHoldPose.FreeHandSideOffset) +- 1e-6
          (a.hand.y) shouldBe HandPlane.SolarPlexus.height +- 1e-6
          TorsoShape.of(d).signedDistance(pose, Vec3.toWorld(pose.placement, a.hand)) should be > 0.05
          HandHoldPose.freeHandTarget(pose, d, hand).distance(a.hand) shouldBe 0.0 +- 1e-9
          a.status shouldBe IKStatus.Reached
        }
      // left hand is left of the right hand when both are free
      if free.size == 2 then armOf(pose, Hand.Left).hand.x should be > armOf(pose, Hand.Right).hand.x
  }

  test("a single pair joins 2 hands (one per dancer), BothHands and the crossed holds join 4") {
    for h <- Choices do
      val n = HandHoldPose.connected(h).size
      n shouldBe (if Pairs(h).size == 1 then 2 else 4)
  }

  test("crossed holds: the right pair above the left for rechts oben, the left above the right for links oben") {
    val up = scene(CrossHandsRightUp)
    handWorld(up.leader, Hand.Right).y should be > handWorld(up.leader, Hand.Left).y
    (handWorld(up.leader, Hand.Right).y - handWorld(up.leader, Hand.Left).y) shouldBe (2 * HoldSolver.LayerLift) +- 1e-6
    handWorld(up.follower, Hand.Right).y should be > handWorld(up.follower, Hand.Left).y
    val lo = scene(CrossHandsLeftUp)
    handWorld(lo.leader, Hand.Left).y should be > handWorld(lo.leader, Hand.Right).y
    (handWorld(lo.leader, Hand.Left).y - handWorld(lo.leader, Hand.Right).y) shouldBe (2 * HoldSolver.LayerLift) +- 1e-6
    handWorld(lo.follower, Hand.Left).y should be > handWorld(lo.follower, Hand.Right).y
    // the crossed pairs are R-R and L-L: leader's right hand is joined to the follower's right hand
    handWorld(up.leader, Hand.Right).distance(handWorld(up.follower, Hand.Right)) should be < 0.01
    handWorld(up.leader, Hand.Left).distance(handWorld(up.follower, Hand.Left)) should be < 0.01
  }

  test("the arms are reachable and plausible: bones keep their length, no over-stretch, elbows bent the right way") {
    for h <- Choices; d <- List(Dancer.Leader, Dancer.Follower); hand <- List(Hand.Left, Hand.Right) do
      val a = armOf(scene(h).dancer(d), hand)
      withClue(s"$h $d $hand") {
        a.status shouldBe IKStatus.Reached
        a.shoulder.distance(a.elbow) shouldBe ArmProportions.UpperArm +- 1e-9
        a.elbow.distance(a.hand) shouldBe ArmProportions.ElbowToHand +- 1e-9
        a.shoulder.distance(a.hand) should be <= ArmProportions.Reach
        a.elbowFlexion should be <= math.toRadians(150)
        // an elbow never above the shoulder, and not behind the back
        a.elbow.y should be <= a.shoulder.y + 1e-9
        a.elbow.z should be >= a.shoulder.z - 0.1
      }
  }

  test("free arms are relaxed: the elbow hangs below the shoulder and a bit out to its own side") {
    val s = scene(LeftRight)
    for d <- List(Dancer.Leader, Dancer.Follower); hand <- List(Hand.Left, Hand.Right) do
      if !HandHoldPose.connected(LeftRight).contains(HandRef(d, hand)) then
        val a = armOf(s.dancer(d), hand)
        a.elbow.y should be < a.shoulder.y - 0.1
        (a.elbow.x * hand.lateralSign) should be > (a.shoulder.x * hand.lateralSign) - 0.05
  }

  test("only the arms change: feet, hips, torso and the rest of both poses stay as they are") {
    for h <- Choices do
      val s = scene(h)
      s.leader.copy(leftArm = None, rightArm = None) shouldBe base.leader.copy(leftArm = None, rightArm = None)
      s.follower.copy(leftArm = None, rightArm = None) shouldBe base.follower.copy(leftArm = None, rightArm = None)
  }

  test("every other position keeps its arms whatever hand hold is chosen") {
    for p <- Position.values if p != Position.Open; h <- Choices do
      withClue(s"$p $h") {
        StaticPose.of(p, HandPlanes.Auto, CoupleHeels.Flat, Some(h)) shouldBe StaticPose.of(p, HandPlanes.Auto, CoupleHeels.Flat)
      }
  }

  test("without a hand hold choice Open is unchanged") {
    StaticPose.of(Position.Open, HandPlanes.Auto, CoupleHeels.Flat, None) shouldBe StaticPose.of(Position.Open)
  }

  test("each option gives a different pose of the arms") {
    val arms = Choices.map(h => scene(h).leader.leftArm -> scene(h).leader.rightArm)
    // the two crossed options differ from each other, and from BothHands, by the over / under order and height
    arms.distinct.size shouldBe Choices.size
  }

  test("dancing in Open: the hand hold drives the arms of the dance, the feet and body stay as without") {
    val player = PlayStart.player(openFigure, Timing.On1, Position.Open).toOption.get
    val plain  = player.poseAt(2.0)
    for h <- Choices do
      val p = player.poseAt(2.0, None, CoupleHeels.Flat, Some(h))
      p.leader.copy(leftArm = None, rightArm = None) shouldBe plain.leader.copy(leftArm = None, rightArm = None)
      p.follower.copy(leftArm = None, rightArm = None) shouldBe plain.follower.copy(leftArm = None, rightArm = None)
      for (l, f) <- Pairs(h) do
        handWorld(p.leader, l).distance(handWorld(p.follower, f)) should be < 0.01
      for d <- List(Dancer.Leader, Dancer.Follower); hand <- List(Hand.Left, Hand.Right) do
        armOf(if d == Dancer.Leader then p.leader else p.follower, hand).status shouldBe IKStatus.Reached
  }

  test("dancing in another position: the hand hold changes nothing") {
    val player = PlayStart.player(closedFigure, Timing.On1, Position.Closed).toOption.get
    for beat <- List(-1.0, 0.0, 2.5, 5.0); h <- Choices do
      player.poseAt(beat, None, CoupleHeels.Flat, Some(h)) shouldBe player.poseAt(beat)
  }

  test("the arms follow when the torso moves: the free hand keeps its place relative to the dancer's pelvis") {
    val player = PlayStart.player(openFigure, Timing.On1, Position.Open).toOption.get
    for beat <- List(0.0, 1.0, 3.0, 5.0, 7.0) do
      val p   = player.poseAt(beat, None, CoupleHeels.Flat, Some(LeftRight))
      val rel = armOf(p.leader, Hand.Right).hand - p.leader.pelvis
      rel.z shouldBe (TorsoShape.Leader.halfDepth + HandHoldPose.FreeHandClearance) +- 1e-6
  }
