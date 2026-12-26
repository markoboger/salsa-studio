package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, Hand, HandHold, Position}

class HoldAttractorsSpec extends AnyFunSuite with Matchers:

  // Facing couple ~0.48 m apart: Leader at x = -0.24 facing +x, Follower at x = +0.24 facing -x.
  private val leaderLeftArm   = ArmChain(Vec3(-0.24, 1.40, -0.18), Vec3(-0.14, 1.16, -0.20), Vec3(-0.02, 1.12, -0.16))
  private val leaderRightArm  = ArmChain(Vec3(-0.24, 1.40,  0.18), Vec3(-0.04, 1.20,  0.24), Vec3( 0.20, 1.28,  0.16))
  private val followerLeftArm = ArmChain(Vec3( 0.24, 1.40,  0.18), Vec3( 0.04, 1.20,  0.24), Vec3(-0.16, 1.36,  0.18))
  private val followerRightArm = ArmChain(Vec3(0.24, 1.40, -0.18), Vec3( 0.14, 1.16, -0.20), Vec3( 0.04, 1.10, -0.18))

  private val sampleArms: Map[(Dancer, Hand), ArmChain] = Map(
    (Dancer.Leader, Hand.Left)    -> leaderLeftArm,
    (Dancer.Leader, Hand.Right)   -> leaderRightArm,
    (Dancer.Follower, Hand.Left)  -> followerLeftArm,
    (Dancer.Follower, Hand.Right) -> followerRightArm
  )

  private val sampleSites: Map[AttractorSite, Vec3] = Map(
    AttractorSite.LeaderRightShoulder       -> Vec3(-0.22, 1.45, 0.16),
    AttractorSite.FollowerLeftShoulderBlade -> Vec3( 0.32, 1.34, 0.04),
    AttractorSite.LeaderLeftPalm            -> Vec3( 0.02, 1.12, -0.16),
    AttractorSite.LeaderRightPalm           -> Vec3( 0.26, 1.28,  0.16),
    AttractorSite.FollowerLeftPalm          -> Vec3(-0.22, 1.36,  0.18),
    AttractorSite.FollowerRightPalm         -> Vec3( 0.00, 1.06, -0.22)
  )

  test("six surface attractors have unique ids and valid anchors") {
    AttractorSite.All.size shouldBe 8
    AttractorSite.All.map(_.id).distinct.size shouldBe 8
    AttractorSite.All.count(_.isPalm) shouldBe 4
    AttractorSite.All.count(!_.isPalm) shouldBe 4
    AttractorSite.All.foreach { site =>
      val a = AttractorSite.anchorOf(site)
      a.boneName should not be empty
      a.fallbackBoneName should not be empty
    }
  }

  test("Closed and HalfOpen map to shoulder, shoulder-blade, and Left-Right hand magnets") {
    HoldAttractors.pairsFor(Some(Position.Closed), None) shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeftRight,
      MagnetPair.ElbowUpperArm
    )
    HoldAttractors.pairsFor(Some(Position.HalfOpen), None) shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeftRight,
      MagnetPair.ElbowUpperArm
    )
    HoldAttractors.pairsFor(Some(Position.Closed), Some(HandHold.LeftRight)) shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeftRight,
      MagnetPair.ElbowUpperArm
    )
  }

  test("Open and handholds map to exact palm-to-palm pairs") {
    HoldAttractors.pairsFor(Some(Position.Open), None) shouldBe Set.empty
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.LeftRight)) shouldBe Set(MagnetPair.LeftRight)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.RightLeft)) shouldBe Set(MagnetPair.RightLeft)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.RightRight)) shouldBe Set(MagnetPair.RightRight)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.LeftLeft)) shouldBe Set(MagnetPair.LeftLeft)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.BothHands)) shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.CrossHandsRightUp)) shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.CrossHandsLeftUp)) shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    HoldAttractors.pairsFor(None, Some(HandHold.BothHands)) shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    HoldAttractors.pairsFor(None, None) shouldBe Set.empty
  }

  test("palm-to-palm attraction pulls both hands to their meeting midpoint") {
    val res = HoldAttractors.solve(sampleSites, sampleArms, Map(MagnetPair.LeftRight -> 1.0))
    val stat = res.pairStats.find(_.pair == MagnetPair.LeftRight).valueOrFail
    stat.beforeDistance should be > 0.05
    stat.afterDistance should be < 1e-3
    res.offsetFor(Dancer.Leader, Hand.Left) shouldBe defined
    res.offsetFor(Dancer.Follower, Hand.Right) shouldBe defined
    // Other arms remain untouched
    res.offsetFor(Dancer.Leader, Hand.Right) shouldBe None
    res.offsetFor(Dancer.Follower, Hand.Left) shouldBe None

    // Applying solved offsets through ArmIk preserves bone lengths and brings palms together
    val lOff = res.offsetFor(Dancer.Leader, Hand.Left).get
    val fOff = res.offsetFor(Dancer.Follower, Hand.Right).get
    val lIk  = ArmIk.solve(leaderLeftArm, ArmTarget(hand = Some(lOff)))
    val fIk  = ArmIk.solve(followerRightArm, ArmTarget(hand = Some(fOff)))
    (lIk.elbow - leaderLeftArm.shoulder).length shouldBe leaderLeftArm.upperLength +- 1e-5
    (lIk.hand - lIk.elbow).length shouldBe leaderLeftArm.lowerLength +- 1e-5
    (fIk.elbow - followerRightArm.shoulder).length shouldBe followerRightArm.upperLength +- 1e-5
    (fIk.hand - fIk.elbow).length shouldBe followerRightArm.lowerLength +- 1e-5
  }

  test("palm-to-shoulder and palm-to-scapula attract hands onto body surfaces") {
    val weights = Map(
      MagnetPair.LeaderRightToFollowerScapula -> 1.0,
      MagnetPair.FollowerLeftToLeaderShoulder -> 1.0
    )
    val res = HoldAttractors.solve(sampleSites, sampleArms, weights)
    val scap = res.pairStats.find(_.pair == MagnetPair.LeaderRightToFollowerScapula).valueOrFail
    val shld = res.pairStats.find(_.pair == MagnetPair.FollowerLeftToLeaderShoulder).valueOrFail
    scap.beforeDistance should be > 0.10
    scap.afterDistance should be < 1e-3
    shld.beforeDistance should be > 0.08
    shld.afterDistance should be < 1e-3
  }

  test("reachability clamping prevents arm hyperextension when target is out of reach") {
    // Place follower's shoulder blade 1.5 m away from leader's right shoulder (beyond ~0.55 m reach),
    // but set maxDistance high so the magnet tries to pull and reach clamping must engage.
    val farSites = sampleSites.updated(AttractorSite.FollowerLeftShoulderBlade, Vec3(1.25, 1.32, 0.12))
    val res = HoldAttractors.solve(
      farSites,
      sampleArms,
      Map(MagnetPair.LeaderRightToFollowerScapula -> 1.0),
      softDistance = 2.0,
      maxDistance = 3.0
    )
    val stat = res.pairStats.find(_.pair == MagnetPair.LeaderRightToFollowerScapula).valueOrFail
    stat.clamped shouldBe true
    val targetWrist = res.wristTargets((Dancer.Leader, Hand.Right))
    val maxReach    = leaderRightArm.upperLength + leaderRightArm.lowerLength - HoldAttractors.DefaultReachMargin
    (targetWrist - leaderRightArm.shoulder).length should be <= (maxReach + 1e-6)
  }

  test("distance falloff smoothly disables magnets when partners are far apart") {
    HoldAttractors.distanceFalloff(0.20) shouldBe 1.0 +- 1e-9
    HoldAttractors.distanceFalloff(HoldAttractors.DefaultSoftDistance) shouldBe 1.0 +- 1e-9
    HoldAttractors.distanceFalloff(HoldAttractors.DefaultMaxDistance) shouldBe 0.0 +- 1e-9
    HoldAttractors.distanceFalloff(1.50) shouldBe 0.0 +- 1e-9
    val mid = (HoldAttractors.DefaultSoftDistance + HoldAttractors.DefaultMaxDistance) / 2.0
    HoldAttractors.distanceFalloff(mid) shouldBe 0.5 +- 1e-6
  }

  test("MagnetBlendState ramps smoothly in and out across hold transitions") {
    val active = Set(MagnetPair.LeftRight, MagnetPair.LeaderRightToFollowerScapula)
    val s0 = MagnetBlendState.Empty
    val s1 = s0.step(active, dtSeconds = 0.125, rampSeconds = 0.25)
    s1.weightOf(MagnetPair.LeftRight) shouldBe 0.5 +- 1e-6
    val s2 = s1.step(active, dtSeconds = 0.125, rampSeconds = 0.25)
    s2.weightOf(MagnetPair.LeftRight) shouldBe 1.0 +- 1e-6

    // Transition to Open (drop scapula magnet, keep LeftRight)
    val s3 = s2.step(Set(MagnetPair.LeftRight), dtSeconds = 0.125, rampSeconds = 0.25)
    s3.weightOf(MagnetPair.LeftRight) shouldBe 1.0 +- 1e-6
    s3.weightOf(MagnetPair.LeaderRightToFollowerScapula) shouldBe 0.5 +- 1e-6
    val s4 = s3.step(Set(MagnetPair.LeftRight), dtSeconds = 0.125, rampSeconds = 0.25)
    s4.weightOf(MagnetPair.LeaderRightToFollowerScapula) shouldBe 0.0 +- 1e-6
    s4.effectiveWeights.keySet shouldBe Set(MagnetPair.LeftRight)
  }

  test("MagnetSettings toggle, overrides, and JSON codec round-trip") {
    val off = MagnetSettings.Default
    off.effectivePairs(Some(Position.Closed), None) shouldBe Set.empty

    val on = off.toggled
    on.enabled shouldBe true
    on.effectivePairs(Some(Position.Closed), None) shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeftRight,
      MagnetPair.ElbowUpperArm
    )

    // Override one pair off and another pair on
    val auto = HoldAttractors.pairsFor(Some(Position.Closed), None)
    val custom = on
      .togglePair(MagnetPair.LeftRight, auto)
      .togglePair(MagnetPair.RightRight, auto)
      .withStrength(0.75)
    custom.effectivePairs(Some(Position.Closed), None) shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.RightRight,
      MagnetPair.ElbowUpperArm
    )

    val json = MagnetSettingsCodec.encode(custom)
    MagnetSettingsCodec.decode(json) shouldBe Right(custom)
  }

  test("detectHold reads active bar Position and active row HandHold from LeaderboardTable") {
    val rows = Vector(
      LeaderboardRow(1, 1, 0, Some(1), "Basic", None, None, false, LeaderboardRuleStatus.Valid, "", false, handHold = Some(HandHold.LeftRight)),
      LeaderboardRow(1, 2, 1, Some(2), "Basic", None, None, false, LeaderboardRuleStatus.Valid, "", false, handHold = None),
      LeaderboardRow(1, 3, 2, Some(3), "Basic", None, None, false, LeaderboardRuleStatus.Valid, "", false, handHold = Some(HandHold.BothHands))
    )
    val table = LeaderboardTable(
      figureName = "Test",
      rows = rows,
      activeBar = 1,
      activeCount = 3,
      barStartPositions = Map(1 -> Some(Position.Open)),
      barStartHandHolds = Map(1 -> Some(HandHold.LeftRight))
    )
    HoldAttractors.detectHold(table) shouldBe (Some(Position.Open), Some(HandHold.BothHands))
    HoldAttractors.detectHold(table.copy(activeCount = 2)) shouldBe (Some(Position.Open), Some(HandHold.LeftRight))
  }


  test("elbow upper-arm magnets sit close to the elbow, leader outside and follower inside") {
    val leaderSite = HoldAttractors.leaderElbowMagnet(leaderRightArm)
    val followerSite = HoldAttractors.followerElbowMagnet(followerLeftArm)
    val lAlong = (leaderRightArm.elbow - leaderRightArm.shoulder).length
    val fAlong = (followerLeftArm.elbow - followerLeftArm.shoulder).length
    val lCenter = leaderRightArm.elbow.lerp(leaderRightArm.shoulder, HoldAttractors.ElbowMagnetProximal)
    val fCenter = followerLeftArm.elbow.lerp(followerLeftArm.shoulder, HoldAttractors.ElbowMagnetProximal)
    (leaderSite - lCenter).length shouldBe HoldAttractors.UpperArmRadius +- 1e-6
    (followerSite - fCenter).length shouldBe HoldAttractors.UpperArmRadius +- 1e-6
    (lCenter - leaderRightArm.elbow).length shouldBe lAlong * HoldAttractors.ElbowMagnetProximal +- 1e-6
    (fCenter - followerLeftArm.elbow).length shouldBe fAlong * HoldAttractors.ElbowMagnetProximal +- 1e-6
    leaderSite.y should be > lCenter.y - 1e-9
    followerSite.y should be < fCenter.y + 1e-9
    HoldAttractors.pairsFor(Some(Position.Closed), None) should contain(MagnetPair.ElbowUpperArm)
    HoldAttractors.pairsFor(Some(Position.HalfOpen), None) should contain(MagnetPair.ElbowUpperArm)
    HoldAttractors.pairsFor(Some(Position.Open), Some(HandHold.BothHands)) should not contain MagnetPair.ElbowUpperArm
  }

  test("elbow seating puts the follower elbow above the leader upper-arm magnet") {
    val leader = leaderRightArm
    val follower = followerLeftArm.copy(elbow = followerLeftArm.elbow + Vec3(0.0, -0.08, 0.0))
    val seat = HoldAttractors.seatFollowerElbow(leader, follower, 1.0)
    seat.afterDistance should be < seat.beforeDistance + 1e-6
    seat.elbowAbove shouldBe true
    seat.followerElbow.y should be >= seat.leaderSite.y - 1e-6
    (seat.followerElbow - follower.shoulder).length shouldBe follower.upperLength +- 1e-5
    val unchanged = HoldAttractors.seatFollowerElbow(leader, follower, 0.0)
    unchanged.followerElbow.distance(follower.elbow) shouldBe 0.0 +- 1e-9
  }

  test("auto spacing increases only when hand displacement exceeds the threshold") {
    HoldAttractors.spacingDelta(0.02, autoSpacing = true) shouldBe 0.0
    HoldAttractors.spacingDelta(HoldAttractors.SpacingThreshold, autoSpacing = true) shouldBe 0.0
    HoldAttractors.spacingDelta(0.20, autoSpacing = false) shouldBe 0.0
    val mid = HoldAttractors.spacingDelta(HoldAttractors.SpacingThreshold + 0.02, autoSpacing = true)
    mid should be > 0.0
    val far = HoldAttractors.spacingDelta(0.30, autoSpacing = true)
    far should be > mid
    far should be <= HoldAttractors.SpacingMax + 1e-9
    HoldAttractors.spacingDelta(2.0, autoSpacing = true) shouldBe HoldAttractors.SpacingMax +- 1e-9
    val axis = HoldAttractors.separationAxis(Vec3(-0.2, 1, 0), Vec3(0.3, 1, 0))
    axis.x shouldBe 1.0 +- 1e-9
    axis.y shouldBe 0.0 +- 1e-9
  }

  extension [A](opt: Option[A])
    private def valueOrFail: A = opt.getOrElse(fail("Expected Some but got None"))

