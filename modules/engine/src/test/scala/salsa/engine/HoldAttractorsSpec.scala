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
    val on = MagnetSettings.Default
    on.enabled shouldBe true
    on.autoFromHold shouldBe true
    on.showMarkers shouldBe false

    val off = on.toggled
    off.enabled shouldBe false
    off.effectivePairs(Some(Position.Closed), None) shouldBe Set.empty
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

  test("MagnetSettings clamps strength to [0, 400%] and the codec round-trips boosted strengths") {
    MagnetSettings.MaxStrength shouldBe 4.0
    MagnetSettings.Default.strength shouldBe 1.0
    MagnetSettings.Default.withStrength(2.5).strength shouldBe 2.5
    MagnetSettings.Default.withStrength(4.0).clampedStrength shouldBe 4.0
    MagnetSettings.Default.withStrength(7.0).strength shouldBe 4.0
    MagnetSettings.Default.withStrength(-1.0).strength shouldBe 0.0
    MagnetSettings.Default.withStrength(0.6).clampedStrength shouldBe 0.6
    MagnetSettings(strength = 9.0).clampedStrength shouldBe 4.0
    MagnetSettings(strength = Double.NaN).clampedStrength shouldBe 1.0

    for s <- Seq(2.5, 4.0) do
      val settings = MagnetSettings.Default.withStrength(s)
      val decoded = MagnetSettingsCodec.decode(MagnetSettingsCodec.encode(settings))
      decoded shouldBe Right(settings)
      decoded.map(_.strength) shouldBe Right(s)
    MagnetSettingsCodec.decode("""{"strength": 6.0}""").map(_.strength) shouldBe Right(4.0)
    MagnetSettingsCodec.decode("""{"strength": 0.4}""").map(_.strength) shouldBe Right(0.4)
  }

  test("solve below 100% keeps the previous behaviour and strengths above 400% behave like 400%") {
    val weights = Map(MagnetPair.LeftRight -> 1.0, MagnetPair.LeaderRightToFollowerScapula -> 1.0)
    for s <- Seq(0.25, 0.5, 0.75, 1.0) do
      val res = HoldAttractors.solve(sampleSites, sampleArms, weights, strength = s)
      res.pairStats.foreach { st =>
        st.weight should be <= s + 1e-9
      }
    val full = HoldAttractors.solve(sampleSites, sampleArms, weights, strength = 1.0)
    val half = HoldAttractors.solve(sampleSites, sampleArms, weights, strength = 0.5)
    half.pairStats.find(_.pair == MagnetPair.LeftRight).valueOrFail.weight shouldBe 0.5 +- 1e-9
    full.pairStats.find(_.pair == MagnetPair.LeftRight).valueOrFail.weight shouldBe 1.0 +- 1e-9
    HoldAttractors.solve(sampleSites, sampleArms, weights, strength = 6.0) shouldBe
      HoldAttractors.solve(sampleSites, sampleArms, weights, strength = 4.0)
  }

  test("solve above 100% pulls measurably stronger for separations outside the soft distance without overshooting") {
    // Move the follower's right palm away so the LeftRight pair starts ~0.72 m apart (between 0.55 m soft and 0.90 m max).
    val wideSites = sampleSites.updated(AttractorSite.FollowerRightPalm, Vec3(0.62, 1.02, -0.30))
    val wideArms = sampleArms.updated(
      (Dancer.Follower, Hand.Right),
      followerRightArm.copy(hand = followerRightArm.hand + (Vec3(0.62, 1.02, -0.30) - sampleSites(AttractorSite.FollowerRightPalm)))
    )
    val weights = Map(MagnetPair.LeftRight -> 1.0)
    def stat(s: Double) = HoldAttractors.solve(wideSites, wideArms, weights, strength = s)
      .pairStats.find(_.pair == MagnetPair.LeftRight).valueOrFail
    val s100 = stat(1.0)
    val s200 = stat(2.0)
    val s400 = stat(4.0)
    s100.beforeDistance should be > HoldAttractors.DefaultSoftDistance
    s100.beforeDistance should be < HoldAttractors.DefaultMaxDistance
    s100.weight should be < 1.0
    s200.afterDistance should be < s100.afterDistance - 0.01
    s400.afterDistance should be <= s200.afterDistance + 1e-9
    // Never past the meeting point: the remaining gap cannot be negative and the pull fraction stays <= 1.
    Seq(s100, s200, s400).foreach { st =>
      st.weight should be <= 1.0 + 1e-9
      st.afterDistance should be >= -1e-9
      st.afterDistance should be <= st.beforeDistance + 1e-9
    }
    s400.weight shouldBe 1.0 +- 1e-9
  }

  test("solve above 100% still attracts beyond the old maximum distance where 100% does nothing") {
    val farSites = sampleSites.updated(AttractorSite.FollowerRightPalm, Vec3(0.95, 1.00, -0.40))
    val farArms = sampleArms.updated(
      (Dancer.Follower, Hand.Right),
      followerRightArm.copy(hand = followerRightArm.hand + (Vec3(0.95, 1.00, -0.40) - sampleSites(AttractorSite.FollowerRightPalm)))
    )
    val weights = Map(MagnetPair.LeftRight -> 1.0)
    val d = farSites(AttractorSite.LeaderLeftPalm).distance(farSites(AttractorSite.FollowerRightPalm))
    d should be > HoldAttractors.DefaultMaxDistance
    val r100 = HoldAttractors.solve(farSites, farArms, weights, strength = 1.0)
    r100.armOffsets shouldBe empty
    val r400 = HoldAttractors.solve(farSites, farArms, weights, strength = 4.0)
    r400.armOffsets should not be empty
    r400.pairStats.find(_.pair == MagnetPair.LeftRight).valueOrFail.afterDistance should be < d
  }

  test("elbow seating gains authority above 100% and auto spacing never grows with strength") {
    val leader = leaderRightArm
    val follower = followerLeftArm.copy(elbow = followerLeftArm.elbow + Vec3(0.0, -0.08, 0.0))
    val seat1 = HoldAttractors.seatFollowerElbow(leader, follower, 1.0)
    val seat4 = HoldAttractors.seatFollowerElbow(leader, follower, 4.0)
    seat4.afterDistance should be <= seat1.afterDistance + 1e-9
    (seat4.followerElbow - follower.shoulder).length shouldBe follower.upperLength +- 1e-5
    HoldAttractors.seatFollowerElbow(leader, follower, 0.0).followerElbow.distance(follower.elbow) shouldBe 0.0 +- 1e-9

    // Auto spacing is a function of hand displacement only and stays capped at SpacingMax (8 cm).
    for d <- Seq(0.02, 0.10, 0.12, 0.20, 0.30, 2.0) do
      HoldAttractors.spacingDelta(d, autoSpacing = true) should be <= HoldAttractors.SpacingMax + 1e-9
    HoldAttractors.spacingDelta(2.0, autoSpacing = true) shouldBe HoldAttractors.SpacingMax +- 1e-9
    HoldAttractors.spacingDelta(0.30, autoSpacing = false) shouldBe 0.0
  }

  test("magnet pair distances decrease monotonically from 0% to 100% to 200% to 400% (no repulsion)") {
    val wideSites = sampleSites.updated(AttractorSite.FollowerRightPalm, Vec3(0.62, 1.02, -0.30))
    val wideArms = sampleArms.updated(
      (Dancer.Follower, Hand.Right),
      followerRightArm.copy(hand = followerRightArm.hand + (Vec3(0.62, 1.02, -0.30) - sampleSites(AttractorSite.FollowerRightPalm)))
    )
    val cases = Seq(
      (sampleSites, sampleArms, Map(MagnetPair.LeftRight -> 1.0)),
      (sampleSites, sampleArms, Map(MagnetPair.LeaderRightToFollowerScapula -> 1.0, MagnetPair.FollowerLeftToLeaderShoulder -> 1.0)),
      (wideSites, wideArms, Map(MagnetPair.LeftRight -> 1.0)),
      (sampleSites, sampleArms, Map(MagnetPair.LeftRight -> 0.5, MagnetPair.LeaderRightToFollowerScapula -> 0.6))
    )
    for (sites, arms, weights) <- cases; pair <- weights.keys do
      val a = sites(pair.a)
      val b = sites(pair.b)
      val unpulled = a.distance(b)
      val distances = Seq(0.0, 0.5, 1.0, 2.0, 3.0, 4.0).map { s =>
        val res = HoldAttractors.solve(sites, arms, weights, strength = s)
        val after = res.pairStats.find(_.pair == pair).map(_.afterDistance).getOrElse(unpulled)
        // Each moved palm ends up closer to its partner site, never farther, and never past the target.
        for (key, off) <- res.armOffsets do
          val site = AttractorSite.palmOf(key._1, key._2)
          if site == pair.a then (a + off).distance(b) should be <= unpulled + 1e-9
          if site == pair.b then (b + off).distance(a) should be <= unpulled + 1e-9
        after
      }
      distances.head shouldBe unpulled +- 1e-9
      distances.sliding(2).foreach { w => w(1) should be <= w(0) + 1e-9 }
      distances.last should be < unpulled
      // Auto spacing computed from the solved displacement never exceeds the 8 cm cap at any strength.
      for s <- Seq(1.0, 2.0, 4.0) do
        val disp = HoldAttractors.maxHandDisplacement(HoldAttractors.solve(sites, arms, weights, strength = s))
        HoldAttractors.spacingDelta(disp, autoSpacing = true) should be <= HoldAttractors.SpacingMax + 1e-9
  }

  // ---- KS-156: clavicle follow-through, mutual elbow seating, reach-driven spacing ----------------------------

  private def angleBetween(a: Vec3, b: Vec3): Double =
    val c = math.max(-1.0, math.min(1.0, a.normalized.dot(b.normalized)))
    math.acos(c)

  test("clavicle follow-through is 0 deg at strength 0 or when no magnet pulls the arm") {
    val clav = leaderRightArm.shoulder - Vec3(-0.12, 0.05, 0.0)
    val target = leaderRightArm.hand + Vec3(0.25, 0.05, 0.0)
    HoldAttractors.clavicleFollow(clav, leaderRightArm, target, pull = 1.0, strength = 0.0).angleRad shouldBe 0.0 +- 1e-12
    HoldAttractors.clavicleFollow(clav, leaderRightArm, target, pull = 0.0, strength = 1.0).angleRad shouldBe 0.0 +- 1e-12
    HoldAttractors.clavicleFollow(clav, leaderRightArm, target, pull = 0.0, strength = 4.0).isZero shouldBe true
    HoldAttractors.clavicleLimit(0.0) shouldBe 0.0 +- 1e-12
  }

  test("clavicle follow-through swings the shoulder joint toward the target and reduces the remaining wrist gap") {
    val clav = leaderRightArm.shoulder - Vec3(-0.12, 0.05, 0.0)
    // Target beyond the arm's reach shell.
    val reach = leaderRightArm.upperLength + leaderRightArm.lowerLength
    val dir = (leaderRightArm.hand - leaderRightArm.shoulder).normalized
    val target = leaderRightArm.shoulder + dir * (reach + 0.08)
    val follow = HoldAttractors.clavicleFollow(clav, leaderRightArm, target, pull = 1.0, strength = 1.0)
    follow.angleRad should be > 0.0
    val c = leaderRightArm.shoulder - clav
    val moved = HoldAttractors.rotateVector(c, follow.axis, follow.angleRad)
    val newShoulder = clav + moved
    (moved.length) shouldBe c.length +- 1e-9
    angleBetween(moved, target - clav) should be < angleBetween(c, target - clav)
    newShoulder.distance(target) should be < leaderRightArm.shoulder.distance(target)
    val gapBefore = leaderRightArm.shoulder.distance(target) - reach
    val gapAfter = newShoulder.distance(target) - reach
    gapAfter should be < gapBefore
  }

  test("clavicle follow-through respects the anatomical clamp even at 400% and scales smoothly from 100% to 400%") {
    val clav = leaderRightArm.shoulder - Vec3(-0.12, 0.05, 0.0)
    val reach = leaderRightArm.upperLength + leaderRightArm.lowerLength
    // Target far beyond reach and almost opposite to the clavicle direction: the needed swing is huge.
    val target = clav - (leaderRightArm.shoulder - clav).normalized * (reach * 2.0) + Vec3(0.0, 0.3, 0.0)
    val lim100 = math.toDegrees(HoldAttractors.clavicleLimit(1.0))
    val lim400 = math.toDegrees(HoldAttractors.clavicleLimit(4.0))
    lim100 should be >= 8.0
    lim100 should be <= 12.0
    lim400 should be >= 15.0
    lim400 should be <= 20.0
    val angles = Seq(0.0, 0.5, 1.0, 2.0, 3.0, 4.0).map(s => HoldAttractors.clavicleFollow(clav, leaderRightArm, target, 1.0, s).angleDeg)
    angles.head shouldBe 0.0 +- 1e-12
    angles.sliding(2).foreach(w => w(1) should be >= w(0) - 1e-9)
    angles(2) should be <= lim100 + 1e-9
    angles.last should be <= lim400 + 1e-9
    angles.last should be <= 20.0
    for s <- Seq(0.25, 1.0, 2.5, 4.0, 9.0) do
      HoldAttractors.clavicleFollow(clav, leaderRightArm, target, 1.0, s).angleRad should be <= HoldAttractors.clavicleLimit(s) + 1e-12
    // limit itself grows smoothly and monotonically
    val lims = Seq(0.0, 0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0).map(HoldAttractors.clavicleLimit)
    lims.sliding(2).foreach(w => w(1) should be >= w(0) - 1e-12)
  }

  test("mutual elbow seating adjusts both elbows toward each other, shrinks the elbow gap, keeps follower elbow above and palms fixed") {
    // Crossbody-Lead-like pose (FlowHMR, beat 1, magnets at 100 %) where follower-only seating barely helps.
    val leader = ArmChain(Vec3(-0.371, 1.352, -0.051), Vec3(-0.478, 1.115, -0.155), Vec3(-0.697, 1.247, -0.173))
    val follower = ArmChain(Vec3(-0.552, 1.363, -0.187), Vec3(-0.354, 1.211, -0.281), Vec3(-0.362, 1.386, -0.101))
    val mutual = HoldAttractors.seatMutualElbows(leader, follower, 1.0)
    val followerOnly = HoldAttractors.seatFollowerElbow(leader, follower, 1.0)
    mutual.afterDistance should be < mutual.beforeDistance
    mutual.afterDistance should be < followerOnly.afterDistance
    mutual.leaderElbow.distance(leader.elbow) should be > 1e-4
    mutual.followerElbow.distance(follower.elbow) should be > 1e-4
    mutual.elbowAbove shouldBe true
    mutual.followerElbow.y should be >= mutual.leaderSite.y - 1e-6
    // Swivel keeps bone lengths and the palm (hand) positions: hands are inputs and stay fixed.
    (mutual.leaderElbow - leader.shoulder).length shouldBe leader.upperLength +- 1e-6
    (mutual.followerElbow - follower.shoulder).length shouldBe follower.upperLength +- 1e-6
    (mutual.leaderElbow - leader.hand).length shouldBe leader.lowerLength +- 1e-6
    (mutual.followerElbow - follower.hand).length shouldBe follower.lowerLength +- 1e-6
    // Leader share is the smaller one and stays within the natural swivel clamp.
    val leaderMove = mutual.leaderElbow.distance(leader.elbow)
    val followerMove = mutual.followerElbow.distance(follower.elbow)
    leaderMove should be < followerMove
    // strength 0 leaves both elbows untouched
    val zero = HoldAttractors.seatMutualElbows(leader, follower, 0.0)
    zero.followerElbow.distance(follower.elbow) shouldBe 0.0 +- 1e-9
    zero.leaderElbow.distance(leader.elbow) shouldBe 0.0 +- 1e-9
    // monotonic in strength
    val ds = Seq(0.0, 0.5, 1.0, 2.0, 3.0, 4.0).map(w => HoldAttractors.seatMutualElbows(leader, follower, w).afterDistance)
    ds.sliding(2).foreach(w => w(1) should be <= w(0) + 1e-9)
  }

  test("reach-driven auto spacing keeps good spacing, brings over-extended couples closer, and has no 8 cm cap") {
    val closed = Map(MagnetPair.LeaderRightToFollowerScapula -> 1.0, MagnetPair.FollowerLeftToLeaderShoulder -> 1.0, MagnetPair.LeftRight -> 1.0)
    // Comfortable closed hold: every contact is reachable within ComfortExtension, so nothing changes.
    // Every contact already closed: body sites sit on the palms, hand-to-hand palms coincide.
    val nearSites = sampleSites ++ Map(
      AttractorSite.FollowerLeftShoulderBlade -> sampleSites(AttractorSite.LeaderRightPalm),
      AttractorSite.LeaderRightShoulder       -> sampleSites(AttractorSite.FollowerLeftPalm),
      AttractorSite.FollowerRightPalm         -> sampleSites(AttractorSite.LeaderLeftPalm)
    )
    // Bent arms (hands pulled back toward the shoulders) reach those closed contacts comfortably.
    val bentArms = sampleArms.map { (k, c) => k -> c.copy(hand = c.shoulder.lerp(c.hand, 0.6)) }
    HoldAttractors.reachSpacing(nearSites, bentArms, closed, autoSpacing = true) shouldBe 0.0 +- 1e-9
    // Spacing is never positive (never pushes apart) unless an arm is cramped.
    HoldAttractors.reachSpacing(sampleSites, sampleArms, closed, autoSpacing = true) should be <= 0.0
    HoldAttractors.reachSpacing(sampleSites, sampleArms, closed, autoSpacing = false) shouldBe 0.0 +- 1e-9
    HoldAttractors.reachSpacing(sampleSites, sampleArms, Map.empty, autoSpacing = true) shouldBe 0.0 +- 1e-9

    // Move the follower 0.6 m away: contacts become unreachable, spacing brings the couple closer (negative), beyond 8 cm if needed.
    val shift = Vec3(0.6, 0.0, 0.0)
    def shiftFollower(p: Vec3): Vec3 = p + shift
    val farSites = sampleSites.map { (k, v) => if k.dancer == Dancer.Follower then k -> shiftFollower(v) else k -> v }
    val farArms = sampleArms.map { (k, c) =>
      if k._1 == Dancer.Follower then k -> ArmChain(shiftFollower(c.shoulder), shiftFollower(c.elbow), shiftFollower(c.hand)) else k -> c
    }
    val far = HoldAttractors.reachSpacing(farSites, farArms, closed, autoSpacing = true)
    far should be < 0.0
    math.abs(far) should be <= HoldAttractors.MaxApproach + 1e-9
    val farther = HoldAttractors.reachSpacing(
      farSites.map { (k, v) => if k.dancer == Dancer.Follower then k -> (v + shift) else k -> v },
      farArms.map { (k, c) => if k._1 == Dancer.Follower then k -> ArmChain(c.shoulder + shift, c.elbow + shift, c.hand + shift) else k -> c },
      closed,
      autoSpacing = true
    )
    math.abs(farther) should be > HoldAttractors.SpacingMax
  }

  test("LeaderRightShoulder anchor sits on the outer back shoulder, about 10 cm outward and 5 cm back") {
    val a = AttractorSite.anchorOf(AttractorSite.LeaderRightShoulder)
    a.boneName shouldBe "RightShoulder"
    a.fallbackBoneName shouldBe "Spine2"
    // RightArm (outer shoulder joint) is at x ~= -0.10 and Neck at x ~= +0.05, so -x is outward.
    // Previous anchor (-0.025, 0.132, -0.045) moved 10 cm outward and 5 cm back: x = -0.125, z = -0.095.
    a.localOffset.x shouldBe -0.125 +- 1e-9
    a.localOffset.z shouldBe -0.095 +- 1e-9
    a.localOffset.x should be < -0.10
    // y follows the back slope of the outer shoulder so the point stays on the clothed surface.
    a.localOffset.y shouldBe 0.055 +- 1e-9
    // Spine2 fallback follows the same world-space shift and stays on the surface.
    a.fallbackOffset.x shouldBe -0.194 +- 1e-9
    a.fallbackOffset.y shouldBe 0.110 +- 1e-9
    a.fallbackOffset.z shouldBe -0.087 +- 1e-9
    a.fallbackOffset.x should be < -0.102
  }

  // Wrist at origin, palm 6.5 cm out along +x, target off to the side so the palm has to swing toward it.
  private val wristP = Vec3(0.0, 1.3, 0.0)
  private val palmP  = Vec3(0.065, 1.3, 0.0)
  private val palmTarget = Vec3(0.03, 1.3, 0.06)

  test("wrist/palm follow-through is 0 deg at strength 0 or when no magnet pulls the palm") {
    HoldAttractors.wristPalmFollow(wristP, palmP, palmTarget, pull = 1.0, strength = 0.0).angleRad shouldBe 0.0 +- 1e-12
    HoldAttractors.wristPalmFollow(wristP, palmP, palmTarget, pull = 0.0, strength = 1.0).angleRad shouldBe 0.0 +- 1e-12
    HoldAttractors.wristPalmFollow(wristP, palmP, palmTarget, pull = 0.0, strength = 4.0).isZero shouldBe true
    HoldAttractors.wristLimit(0.0) shouldBe 0.0 +- 1e-12
    // palm already pointing at the target: nothing to do
    HoldAttractors.wristPalmFollow(wristP, palmP, Vec3(0.2, 1.3, 0.0), pull = 1.0, strength = 1.0).isZero shouldBe true
  }

  test("wrist/palm follow-through swings the palm toward its target and shrinks the palm-to-target gap") {
    val follow = HoldAttractors.wristPalmFollow(wristP, palmP, palmTarget, pull = 1.0, strength = 1.0)
    follow.angleRad should be > 0.0
    val moved = HoldAttractors.palmAfterWristFollow(wristP, palmP, follow)
    moved.distance(wristP) shouldBe palmP.distance(wristP) +- 1e-9
    angleBetween(moved - wristP, palmTarget - wristP) should be < angleBetween(palmP - wristP, palmTarget - wristP)
    moved.distance(palmTarget) should be < palmP.distance(palmTarget)
  }

  test("wrist/palm follow-through respects the anatomical clamp even at 400% and is monotonic from 0% to 400%") {
    // Target almost opposite the palm direction: the needed swing is far beyond the anatomical clamp.
    val opposite = Vec3(-0.06, 1.3, 0.01)
    val lim = math.toDegrees(HoldAttractors.WristMaxAngle100)
    lim should be >= 30.0
    lim should be <= 45.0
    val strengths = Seq(0.0, 0.5, 1.0, 2.0, 3.0, 4.0)
    val angles = strengths.map(s => HoldAttractors.wristPalmFollow(wristP, palmP, opposite, 1.0, s).angleDeg)
    angles.head shouldBe 0.0 +- 1e-12
    angles.sliding(2).foreach(w => w(1) should be >= w(0) - 1e-9)
    angles.foreach(a => a should be <= 45.0 + 1e-9)
    for s <- Seq(0.25, 1.0, 2.5, 4.0, 9.0) do
      HoldAttractors.wristPalmFollow(wristP, palmP, opposite, 1.0, s).angleRad should be <= HoldAttractors.wristLimit(s) + 1e-12
    // palm-to-target gap never grows with strength
    val gaps = strengths.map { s =>
      val f = HoldAttractors.wristPalmFollow(wristP, palmP, palmTarget, 1.0, s)
      HoldAttractors.palmAfterWristFollow(wristP, palmP, f).distance(palmTarget)
    }
    gaps.sliding(2).foreach(w => w(1) should be <= w(0) + 1e-9)
    gaps.last should be < gaps.head
  }

  test("mutual elbow seating with wrist/palm compensation keeps the palm on its contact while the elbow gap closes") {
    // Follower left arm whose palm sits on the leader's right shoulder contact.
    val follower = ArmChain(Vec3(-0.552, 1.363, -0.187), Vec3(-0.354, 1.211, -0.281), Vec3(-0.362, 1.386, -0.101))
    val leader = ArmChain(Vec3(-0.371, 1.352, -0.051), Vec3(-0.478, 1.115, -0.155), Vec3(-0.697, 1.247, -0.173))
    val wrist = follower.hand
    val palmOffset = Vec3(0.02, 0.045, 0.03)
    val palm = wrist + palmOffset
    val contact = palm // palm rests on the contact before the elbow swivel
    // Elbow swivel twists the forearm: the palm offset rotates 40 deg around the forearm axis, lifting the palm off.
    val axis = (follower.hand - follower.elbow).normalized
    val twistedPalm = wrist + HoldAttractors.rotateVector(palmOffset, axis, math.toRadians(40.0))
    val liftedGap = twistedPalm.distance(contact)
    liftedGap should be > 0.01
    // Wrist follow-through turns the palm back toward the contact.
    val follow = HoldAttractors.wristPalmFollow(wrist, twistedPalm, contact, pull = 1.0, strength = 1.0)
    follow.angleRad should be > 0.0
    val followedPalm = HoldAttractors.palmAfterWristFollow(wrist, twistedPalm, follow)
    followedPalm.distance(contact) should be < liftedGap
    // Palm-position compensation: moving the wrist by the updated palm offset puts the palm back on the contact.
    val compensatedWrist = HoldAttractors.compensatedWristTarget(wrist, followedPalm, contact)
    val reanchoredPalm = compensatedWrist + (followedPalm - wrist)
    reanchoredPalm.distance(contact) shouldBe 0.0 +- 1e-9
    // and the mutual elbow seating itself still closes the elbow gap
    val seat = HoldAttractors.seatMutualElbows(leader, follower, 1.0)
    seat.afterDistance should be < seat.beforeDistance
    // strength 0: no wrist follow, palm unchanged
    val zero = HoldAttractors.wristPalmFollow(wrist, twistedPalm, contact, pull = 1.0, strength = 0.0)
    HoldAttractors.palmAfterWristFollow(wrist, twistedPalm, zero).distance(twistedPalm) shouldBe 0.0 +- 1e-12
  }

  test("MagnetSettings enforces strict 1-to-1 hand exclusivity when toggling or overriding hand pairs") {
    val autoBoth = Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    // Toggling RightRight ON while auto has LeftRight + RightLeft must turn off BOTH conflicting pairs
    // (RightLeft shares LeaderRight; LeftRight shares FollowerRight).
    val afterRR = MagnetSettings.Default.togglePair(MagnetPair.RightRight, autoBoth)
    afterRR.effectivePairsFromAuto(autoBoth) shouldBe Set(MagnetPair.RightRight)

    // Toggling RightLeft ON when RightRight is manually active must turn off RightRight.
    val afterRL = afterRR.togglePair(MagnetPair.RightLeft, Set.empty)
    afterRL.effectivePairsFromAuto(Set.empty) shouldBe Set(MagnetPair.RightLeft)

    // Even with stale/manual override RightRight -> true while autoPairs later detects RightLeft,
    // manual override wins and RightLeft is excluded so LeaderRight never pulls both Follower hands.
    val manualRR = MagnetSettings(pairOverrides = Map(MagnetPair.RightRight -> true))
    manualRR.effectivePairsFromAuto(Set(MagnetPair.RightLeft)) shouldBe Set(MagnetPair.RightRight)

    // Disjoint pairs (BothHands = LR + RL, CrossHands = RR + LL) remain allowed together.
    val cross = MagnetSettings(autoFromHold = false)
      .togglePair(MagnetPair.RightRight, Set.empty)
      .togglePair(MagnetPair.LeftLeft, Set.empty)
    cross.effectivePairsFromAuto(Set.empty) shouldBe Set(MagnetPair.RightRight, MagnetPair.LeftLeft)
  }

  test("HoldAttractors.solve never pulls both Follower hands toward LeaderRight when RightLeft and RightRight conflict") {
    val res = HoldAttractors.solve(
      sampleSites,
      sampleArms,
      Map(MagnetPair.RightRight -> 0.8, MagnetPair.RightLeft -> 0.4)
    )
    res.pairStats.map(_.pair) shouldBe Vector(MagnetPair.RightRight)
    res.offsetFor(Dancer.Leader, Hand.Right) shouldBe defined
    res.offsetFor(Dancer.Follower, Hand.Right) shouldBe defined
    res.offsetFor(Dancer.Follower, Hand.Left) shouldBe None

    // Stronger RightLeft wins over weaker RightRight
    val res2 = HoldAttractors.solve(
      sampleSites,
      sampleArms,
      Map(MagnetPair.RightRight -> 0.3, MagnetPair.RightLeft -> 0.9)
    )
    res2.pairStats.map(_.pair) shouldBe Vector(MagnetPair.RightLeft)
    res2.offsetFor(Dancer.Follower, Hand.Left) shouldBe defined
    res2.offsetFor(Dancer.Follower, Hand.Right) shouldBe None
  }

  test("MagnetVisualState shows auto-enabled pairs as AutoOn (turquoise) and untouched pairs as Off") {
    val auto = HoldAttractors.pairsFor(Some(Position.Closed), None)
    val s    = MagnetSettings.Default
    auto.nonEmpty shouldBe true
    for p <- auto do s.visualState(p, auto) shouldBe MagnetVisualState.AutoOn
    for p <- MagnetPair.All.filterNot(auto.contains) do s.visualState(p, auto) shouldBe MagnetVisualState.Off
    MagnetVisualState.AutoOn.cssClass shouldBe "active auto"
    MagnetVisualState.Off.cssClass shouldBe ""
    // master switch off: buttons still show which pairs are selected
    s.copy(enabled = false).visualState(auto.head, auto) shouldBe MagnetVisualState.AutoOn
  }

  test("MagnetVisualState shows manually forced-on pairs as ManualOn (yellow) and manually forced-off auto pairs as ManualOff") {
    val auto = HoldAttractors.pairsFor(Some(Position.Closed), None)
    auto.contains(MagnetPair.LeftRight) shouldBe true
    auto.contains(MagnetPair.RightRight) shouldBe false
    // manually switch an inactive pair on
    val manualOn = MagnetSettings.Default.togglePair(MagnetPair.RightRight, auto)
    manualOn.visualState(MagnetPair.RightRight, auto) shouldBe MagnetVisualState.ManualOn
    manualOn.visualState(MagnetPair.LeaderRightToFollowerScapula, auto) shouldBe MagnetVisualState.AutoOn
    // manually switch an auto pair off
    val manualOff = MagnetSettings.Default.togglePair(MagnetPair.LeftRight, auto)
    manualOff.visualState(MagnetPair.LeftRight, auto) shouldBe MagnetVisualState.ManualOff
    manualOff.visualState(MagnetPair.ElbowUpperArm, auto) shouldBe MagnetVisualState.AutoOn
    // Auto from hold off: every pair switched on by hand is a manual override
    val noAuto = MagnetSettings(autoFromHold = false).togglePair(MagnetPair.ElbowUpperArm, auto)
    noAuto.visualState(MagnetPair.ElbowUpperArm, auto) shouldBe MagnetVisualState.ManualOn
    noAuto.visualState(MagnetPair.LeftRight, auto) shouldBe MagnetVisualState.Off
    MagnetVisualState.ManualOn.cssClass should include("manual-on")
    MagnetVisualState.ManualOff.cssClass should include("manual-off")
    MagnetVisualState.ManualOn.isManual shouldBe true
    MagnetVisualState.ManualOff.isOn shouldBe false
  }

  test("MagnetVisualState marks auto hand pairs displaced by a manual conflicting hand pair as ManualOff") {
    val autoBoth = Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    val afterRR  = MagnetSettings.Default.togglePair(MagnetPair.RightRight, autoBoth)
    afterRR.visualState(MagnetPair.RightRight, autoBoth) shouldBe MagnetVisualState.ManualOn
    afterRR.visualState(MagnetPair.LeftRight, autoBoth) shouldBe MagnetVisualState.ManualOff
    afterRR.visualState(MagnetPair.RightLeft, autoBoth) shouldBe MagnetVisualState.ManualOff
  }

  test("MagnetVisualState: clicking a manual pair back to its automatic state and Reset clear the yellow overrides") {
    val auto = HoldAttractors.pairsFor(Some(Position.Closed), None)
    val manual = MagnetSettings.Default
      .togglePair(MagnetPair.RightLeft, auto)
      .togglePair(MagnetPair.LeftRight, auto)
    manual.visualState(MagnetPair.RightLeft, auto) shouldBe MagnetVisualState.ManualOn
    manual.visualState(MagnetPair.LeftRight, auto) shouldBe MagnetVisualState.ManualOff
    // toggling back returns to the automatic state
    val back = manual.togglePair(MagnetPair.RightLeft, auto).togglePair(MagnetPair.LeftRight, auto)
    for p <- MagnetPair.All do back.visualState(p, auto) shouldBe MagnetSettings.Default.visualState(p, auto)
    // Reset clears all manual overrides: auto pairs turquoise again, others off, nothing yellow
    val reset = manual.clearOverrides
    reset.pairOverrides shouldBe empty
    for p <- MagnetPair.All do
      val v = reset.visualState(p, auto)
      v.isManual shouldBe false
      v shouldBe (if auto.contains(p) then MagnetVisualState.AutoOn else MagnetVisualState.Off)
    // a stored override that agrees with the automatic state is not shown as manual
    MagnetSettings(pairOverrides = Map(MagnetPair.LeftRight -> true)).visualState(MagnetPair.LeftRight, auto) shouldBe MagnetVisualState.AutoOn
  }

  // ---- KS-163: open hand-to-hand holds push a too-close couple apart ------------------------------------------

  /** Facing open couple: leader shoulders around x = 0, follower shoulders around x = gap, hands low between them. */
  /** spread: the captured hands of each pair are moved apart vertically by this much (leader hand down, follower hand
    * up), so the pair midpoint stays put while the captured wrist distance grows, as in a too-close couple whose
    * hands have not met yet.
    */
  private def openArms(gap: Double, handX: Double, spread: Double = 0.0): Map[(Dancer, Hand), ArmChain] = Map(
    (Dancer.Leader, Hand.Left)    -> ArmChain(Vec3(0.0, 1.45, -0.18), Vec3(-0.06, 1.15, -0.30), Vec3(handX, 1.06 - spread / 2, -0.12)),
    (Dancer.Leader, Hand.Right)   -> ArmChain(Vec3(0.0, 1.45, 0.18), Vec3(-0.06, 1.15, 0.30), Vec3(handX, 1.06 - spread / 2, 0.12)),
    (Dancer.Follower, Hand.Left)  -> ArmChain(Vec3(gap, 1.36, 0.16), Vec3(gap - 0.05, 1.12, 0.20), Vec3(handX, 1.05 + spread / 2, 0.10)),
    (Dancer.Follower, Hand.Right) -> ArmChain(Vec3(gap, 1.36, -0.16), Vec3(gap - 0.05, 1.12, -0.20), Vec3(handX, 1.05 + spread / 2, -0.10))
  )

  /** apart: captured palm sites of each pair are moved apart vertically by this much (leader palm down, follower palm
    * up), keeping the pair midpoint, as when the captured hands of a too-close couple have not met yet.
    */
  private def openSites(gap: Double, contactX: Double, y: Double = 1.06, apart: Double = 0.0): Map[AttractorSite, Vec3] = Map(
    AttractorSite.LeaderLeftPalm    -> Vec3(contactX, y - apart / 2, -0.08),
    AttractorSite.LeaderRightPalm   -> Vec3(contactX, y - apart / 2, 0.08),
    AttractorSite.FollowerLeftPalm  -> Vec3(contactX + 0.01, y + apart / 2, 0.08),
    AttractorSite.FollowerRightPalm -> Vec3(contactX + 0.01, y + apart / 2, -0.08)
  )

  test("open handholds push partners apart when they are too close, for LeftRight, RightRight and BothHands") {
    // Contact midpoint only ~0.06 m in front of the leader shoulders: the leader arm is folded beside the body.
    val arms  = openArms(gap = 0.54, handX = 0.06, spread = 0.30)
    val sites = openSites(gap = 0.54, contactX = 0.06, apart = 0.30)
    for weights <- Seq(
        Map(MagnetPair.LeftRight -> 1.0),
        Map(MagnetPair.RightRight -> 1.0),
        Map(MagnetPair.RightLeft -> 1.0),
        Map(MagnetPair.LeftLeft -> 1.0),
        Map(MagnetPair.LeftRight -> 1.0, MagnetPair.RightLeft -> 1.0)
      )
    do
      val s = HoldAttractors.reachSpacing(sites, arms, weights, autoSpacing = true)
      withClue(weights.toString + ": ") {
        s should be > 0.05
        s should be <= HoldAttractors.OpenSeparateMax + 1e-9
        s.isFinite shouldBe true
      }
      HoldAttractors.reachSpacing(sites, arms, weights, autoSpacing = false) shouldBe 0.0 +- 1e-12
  }

  test("open handholds whose captured hands already meet are not pushed apart, even if the contact is near the bodies") {
    // Crossbody Lead BothHands / Outside Turn bar 1: bent arms, captured wrists within ~0.18 m, contact close to the bodies.
    val arms  = openArms(gap = 0.40, handX = 0.06)
    val sites = openSites(gap = 0.40, contactX = 0.06)
    for weights <- Seq(
        Map(MagnetPair.LeftRight -> 1.0),
        Map(MagnetPair.RightLeft -> 1.0),
        Map(MagnetPair.LeftRight -> 1.0, MagnetPair.RightLeft -> 1.0)
      )
    do HoldAttractors.openHoldSeparation(sites, arms, weights) shouldBe 0.0 +- 1e-12
    // The gap factor rises smoothly from 0 to 1 and ignores non-finite input.
    HoldAttractors.openGapFactor(0.10) shouldBe 0.0
    HoldAttractors.openGapFactor(HoldAttractors.OpenGapStart) shouldBe 0.0
    HoldAttractors.openGapFactor(0.22) shouldBe 0.5 +- 1e-9
    HoldAttractors.openGapFactor(0.30) shouldBe 1.0
    HoldAttractors.openGapFactor(Double.NaN) shouldBe 0.0
    val apartSites = openSites(gap = 0.40, contactX = 0.06, apart = 0.30)
    val partial = HoldAttractors.openHoldSeparation(apartSites, openArms(gap = 0.40, handX = 0.06, spread = 0.22), Map(MagnetPair.LeftRight -> 1.0))
    val full    = HoldAttractors.openHoldSeparation(apartSites, openArms(gap = 0.40, handX = 0.06, spread = 0.32), Map(MagnetPair.LeftRight -> 1.0))
    partial should be >= 0.0
    partial should be <= full + 1e-12
    full should be > 0.05
  }

  test("open handholds that already meet comfortably in front of both bodies keep their spacing") {
    val arms  = openArms(gap = 0.72, handX = 0.34)
    val sites = openSites(gap = 0.72, contactX = 0.35)
    HoldAttractors.reachSpacing(sites, arms, Map(MagnetPair.LeftRight -> 1.0), autoSpacing = true) shouldBe 0.0 +- 1e-9
    HoldAttractors.reachSpacing(sites, arms, Map(MagnetPair.LeftRight -> 1.0, MagnetPair.RightLeft -> 1.0), autoSpacing = true) shouldBe 0.0 +- 1e-9
  }

  test("closed and half-open embrace spacing is not changed by the open-hold separation") {
    val arms  = openArms(gap = 0.40, handX = 0.06)
    val sites = openSites(gap = 0.40, contactX = 0.06) ++ Map(
      AttractorSite.LeaderRightShoulder       -> Vec3(0.0, 1.48, 0.16),
      AttractorSite.FollowerLeftShoulderBlade -> Vec3(0.40, 1.34, 0.10)
    )
    val embrace = Set(MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)
    for extra <- Seq(Set.empty[MagnetPair], Set(MagnetPair.LeftRight)) do
      val weights = (embrace ++ extra).map(_ -> 1.0).toMap
      HoldAttractors.openHoldSeparation(sites, arms, weights) shouldBe 0.0 +- 1e-12
      HoldAttractors.reachSpacing(sites, arms, weights, autoSpacing = true) should be <= HoldAttractors.MaxSeparate + 1e-9
  }

  test("overhead Right-Right contacts are not pushed apart and open spacing stays bounded and finite") {
    val arms = openArms(gap = 0.52, handX = 0.30)
    val overhead = openSites(gap = 0.52, contactX = 0.30, y = 1.70)
    HoldAttractors.openHoldSeparation(overhead, arms, Map(MagnetPair.RightRight -> 1.0)) shouldBe 0.0 +- 1e-12
    // Partial weight scales the push; NaN inputs never produce NaN or jumps.
    val sites = openSites(gap = 0.54, contactX = 0.06, apart = 0.30)
    val close = openArms(gap = 0.54, handX = 0.06, spread = 0.30)
    val full = HoldAttractors.reachSpacing(sites, close, Map(MagnetPair.LeftRight -> 1.0), autoSpacing = true)
    val half = HoldAttractors.reachSpacing(sites, close, Map(MagnetPair.LeftRight -> 0.5), autoSpacing = true)
    half shouldBe full * 0.5 +- 1e-9
    val nanSites = sites.updated(AttractorSite.LeaderLeftPalm, Vec3(Double.NaN, 1.0, 0.0))
    val n = HoldAttractors.reachSpacing(nanSites, close, Map(MagnetPair.LeftRight -> 1.0), autoSpacing = true)
    n.isNaN shouldBe false
    val extreme = HoldAttractors.reachSpacing(openSites(0.05, -0.4), openArms(0.05, -0.4), Map(MagnetPair.LeftRight -> 1.0), autoSpacing = true)
    extreme.isFinite shouldBe true
    extreme should be <= HoldAttractors.OpenSeparateMax + 1e-9
  }

  extension [A](opt: Option[A])
    private def valueOrFail: A = opt.getOrElse(fail("Expected Some but got None"))

