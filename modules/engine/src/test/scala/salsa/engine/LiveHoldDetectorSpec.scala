package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{HandHold, Position}

class LiveHoldDetectorSpec extends AnyFunSuite with Matchers:

  /** Builds a clean open-position site map where all pairs start far apart (>= 0.80 m),
    * then overrides specific sites to construct exact contact geometries.
    */
  private def openSites(
      ll: Vec3 = Vec3(-0.35, 1.10, -0.40),
      lr: Vec3 = Vec3(-0.35, 1.10,  0.40),
      fl: Vec3 = Vec3( 0.45, 1.10,  0.40),
      fr: Vec3 = Vec3( 0.45, 1.10, -0.40),
      lShld: Vec3 = Vec3(-0.50, 1.45, 0.25),
      fScap: Vec3 = Vec3( 0.60, 1.34, 0.15),
      lElb: Vec3 = Vec3(-0.45, 1.25,  0.30),
      fElb: Vec3 = Vec3( 0.55, 1.25,  0.30)
  ): Map[AttractorSite, Vec3] = Map(
    AttractorSite.LeaderLeftPalm            -> ll,
    AttractorSite.LeaderRightPalm           -> lr,
    AttractorSite.FollowerLeftPalm          -> fl,
    AttractorSite.FollowerRightPalm         -> fr,
    AttractorSite.LeaderRightShoulder       -> lShld,
    AttractorSite.FollowerLeftShoulderBlade -> fScap,
    AttractorSite.LeaderRightUpperArmOuter  -> lElb,
    AttractorSite.FollowerLeftUpperArmInner -> fElb
  )

  test("detects all four single Open handholds cleanly (LeftRight, RightLeft, RightRight, LeftLeft)") {
    val dLR = LiveHoldDetector.classifyFrame(openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(0.14, 1.10, -0.20)))
    dLR.valid shouldBe true
    dLR.position shouldBe Some(Position.Open)
    dLR.handHold shouldBe Some(HandHold.LeftRight)
    dLR.pairs shouldBe Set(MagnetPair.LeftRight)

    val dRL = LiveHoldDetector.classifyFrame(openSites(lr = Vec3(0.0, 1.10, 0.20), fl = Vec3(0.12, 1.10, 0.20)))
    dRL.position shouldBe Some(Position.Open)
    dRL.handHold shouldBe Some(HandHold.RightLeft)
    dRL.pairs shouldBe Set(MagnetPair.RightLeft)

    val dRR = LiveHoldDetector.classifyFrame(openSites(lr = Vec3(0.0, 1.15, 0.0), fr = Vec3(0.13, 1.15, 0.0)))
    dRR.position shouldBe Some(Position.Open)
    dRR.handHold shouldBe Some(HandHold.RightRight)
    dRR.pairs shouldBe Set(MagnetPair.RightRight)

    val dLL = LiveHoldDetector.classifyFrame(openSites(ll = Vec3(0.0, 1.15, 0.0), fl = Vec3(0.10, 1.15, 0.0)))
    dLL.position shouldBe Some(Position.Open)
    dLL.handHold shouldBe Some(HandHold.LeftLeft)
    dLL.pairs shouldBe Set(MagnetPair.LeftLeft)
  }

  test("detects BothHands, CrossHandsRightUp, CrossHandsLeftUp, and clean Open release (None)") {
    val both = LiveHoldDetector.classifyFrame(openSites(
      ll = Vec3(0.0, 1.10, -0.25), fr = Vec3(0.12, 1.10, -0.25),
      lr = Vec3(0.0, 1.10,  0.25), fl = Vec3(0.14, 1.10,  0.25)
    ))
    both.position shouldBe Some(Position.Open)
    both.handHold shouldBe Some(HandHold.BothHands)
    both.pairs shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)

    val crossRUp = LiveHoldDetector.classifyFrame(openSites(
      lr = Vec3(0.0, 1.24, 0.0), fr = Vec3(0.10, 1.24, 0.0),
      ll = Vec3(0.0, 1.05, 0.0), fl = Vec3(0.12, 1.05, 0.0)
    ))
    crossRUp.position shouldBe Some(Position.Open)
    crossRUp.handHold shouldBe Some(HandHold.CrossHandsRightUp)
    crossRUp.pairs shouldBe Set(MagnetPair.RightRight, MagnetPair.LeftLeft)

    val crossLUp = LiveHoldDetector.classifyFrame(openSites(
      lr = Vec3(0.0, 1.05, 0.0), fr = Vec3(0.10, 1.05, 0.0),
      ll = Vec3(0.0, 1.24, 0.0), fl = Vec3(0.12, 1.24, 0.0)
    ))
    crossLUp.position shouldBe Some(Position.Open)
    crossLUp.handHold shouldBe Some(HandHold.CrossHandsLeftUp)
    crossLUp.pairs shouldBe Set(MagnetPair.RightRight, MagnetPair.LeftLeft)

    val released = LiveHoldDetector.classifyFrame(openSites())
    released.valid shouldBe true
    released.position shouldBe Some(Position.Open)
    released.handHold shouldBe None
    released.pairs shouldBe Set.empty
  }

  test("detects Closed / HalfOpen embrace with ElbowUpperArm and LeftRight, respecting preferred embrace label") {
    val closedSites = openSites(
      ll = Vec3(0.0, 1.12, -0.22), fr = Vec3(0.18, 1.12, -0.22),
      lr = Vec3(0.28, 1.34, 0.14), fScap = Vec3(0.32, 1.34, 0.04),
      fl = Vec3(-0.20, 1.38, 0.18), lShld = Vec3(-0.22, 1.45, 0.16),
      lElb = Vec3(0.02, 1.22, 0.24), fElb = Vec3(0.06, 1.28, 0.24)
    )
    val dClosed = LiveHoldDetector.classifyFrame(closedSites)
    dClosed.position shouldBe Some(Position.Closed)
    dClosed.handHold shouldBe Some(HandHold.LeftRight)
    dClosed.pairs shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.ElbowUpperArm,
      MagnetPair.LeftRight
    )

    val dHalf = LiveHoldDetector.classifyFrame(closedSites, preferredEmbracePosition = Some(Position.HalfOpen))
    dHalf.position shouldBe Some(Position.HalfOpen)
    dHalf.pairs shouldBe dClosed.pairs
  }

  test("strong shoulder contact relaxes scapula threshold for PromptHMR-style wider torso offset (K9:01/03)") {
    val k9Closed = openSites(
      ll = Vec3(0.0, 1.12, -0.25), fr = Vec3(0.33, 1.12, -0.25), // 33 cm LR
      lr = Vec3(0.0, 1.34,  0.10), fScap = Vec3(0.34, 1.34, 0.10), // 34 cm L->Scap
      fl = Vec3(-0.22, 1.40, 0.16), lShld = Vec3(-0.22, 1.45, 0.16), // 5 cm F->Shld (strong!)
      lElb = Vec3(0.0, 1.22, 0.20), fElb = Vec3(0.28, 1.22, 0.20) // 28 cm Elb
    )
    val det = LiveHoldDetector.classifyFrame(k9Closed)
    det.position shouldBe Some(Position.Closed)
    det.pairs should contain allOf (
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.ElbowUpperArm,
      MagnetPair.LeftRight
    )
  }

  test("one-to-one matching prevents assigning one hand to two targets and resolves BothHands vs RR / CrossHands vs LR") {
    // BothHands (LR = 15 cm, RL = 14 cm) while RR is also 16 cm: BothHands must win cleanly, no conflict.
    val bothWithCloseRR = openSites(
      ll = Vec3(-0.07, 1.10, -0.08),
      fr = Vec3( 0.08, 1.10, -0.08), // LR = 15 cm
      lr = Vec3(-0.07, 1.10,  0.08),
      fl = Vec3( 0.07, 1.10,  0.08)  // RL = 14 cm, RR = hypot(0.15, 0.16) = 21.9 cm
    )
    val detBoth = LiveHoldDetector.classifyFrame(bothWithCloseRR)
    detBoth.pairs shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    detBoth.handHold shouldBe Some(HandHold.BothHands)

    // CrossHands (RR = 7 cm, LL = 16 cm) while LR is 17 cm (Behind-the-Back beat 8 geometry): CrossHands must win.
    val crossWithCloseLR = openSites(
      lr = Vec3(0.00, 1.20, 0.00), fr = Vec3(0.07, 1.20, 0.00), // RR = 7 cm
      ll = Vec3(0.00, 1.05, 0.00), fl = Vec3(0.16, 1.05, 0.00)  // LL = 16 cm, LR = hypot(0.07, 0.15) = 16.55 cm
    )
    val detCross = LiveHoldDetector.classifyFrame(crossWithCloseLR)
    detCross.pairs shouldBe Set(MagnetPair.RightRight, MagnetPair.LeftLeft)
    detCross.handHold shouldBe Some(HandHold.CrossHandsRightUp)
  }

  test("spatial hysteresis keeps engaged pair held between enter (28 cm) and exit (38 cm) thresholds and releases beyond 38 cm") {
    // At 33 cm from cold start -> does NOT enter
    val midSites = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(0.33, 1.10, -0.20))
    val (t0, d0) = LiveHoldTracker.Empty.snap(midSites)
    d0.pairs shouldBe Set.empty

    // Engage cleanly at 18 cm
    val closeSites = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(0.18, 1.10, -0.20))
    val (t1, d1) = t0.snap(closeSites)
    d1.pairs shouldBe Set(MagnetPair.LeftRight)

    // Drift slowly out to 34 cm during playback (0.16 m/s, below the velocity-release speed) -> stays held thanks to
    // the exit threshold 38 cm! (A fast jump out to 34 cm is now treated as a release, see the velocity-release test.)
    var tSlow = t1
    var dSlow = d1
    for dist <- Seq(0.22, 0.26, 0.30, 0.34) do
      val (nt, nd) = tSlow.step(openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(dist, 1.10, -0.20)), dtSeconds = 0.25)
      tSlow = nt
      dSlow = nd
    val t2 = tSlow
    val d2 = dSlow
    d2.pairs shouldBe Set(MagnetPair.LeftRight)

    // Separate to 42 cm (beyond 38 cm exit threshold) for 0.12 s -> cleanly releases!
    val farSites = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(0.42, 1.10, -0.20))
    val (_, d3) = t2.step(farSites, dtSeconds = 0.12)
    d3.pairs shouldBe Set.empty
    d3.handHold shouldBe None
  }

  test("temporal debounce filters 1-2 frame glitches during playback but switches cleanly on sustained pose changes") {
    val lrSites = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(0.14, 1.10, -0.20))
    val rrSites = openSites(lr = Vec3(0.0, 1.10,  0.00), fr = Vec3(0.12, 1.10,  0.00))

    val (t0, d0) = LiveHoldTracker.Empty.snap(lrSites)
    d0.pairs shouldBe Set(MagnetPair.LeftRight)

    // 2 frames (32 ms) of RR glitch -> must NOT flicker off LeftRight!
    val (t1, d1) = t0.step(rrSites, dtSeconds = 0.016)
    val (t2, d2) = t1.step(rrSites, dtSeconds = 0.016)
    d1.pairs shouldBe Set(MagnetPair.LeftRight)
    d2.pairs shouldBe Set(MagnetPair.LeftRight)

    // Return to LR -> timer resets cleanly
    val (t3, d3) = t2.step(lrSites, dtSeconds = 0.016)
    d3.pairs shouldBe Set(MagnetPair.LeftRight)

    // Sustained switch to RR over 0.10 s -> RR activates and immediately replaces conflicting LR
    var tr = t3
    var det = d3
    for _ <- 1 to 6 do
      val (nt, nd) = tr.step(rrSites, dtSeconds = 0.02)
      tr = nt
      det = nd
    det.pairs shouldBe Set(MagnetPair.RightRight)
    det.handHold shouldBe Some(HandHold.RightRight)
  }

  test("partial embrace release drops ElbowUpperArm immediately when Follower's left hand leaves Leader's shoulder") {
    val closedSites = openSites(
      ll = Vec3(0.0, 1.12, -0.22), fr = Vec3(0.16, 1.12, -0.22),
      lr = Vec3(0.28, 1.34, 0.14), fScap = Vec3(0.32, 1.34, 0.04),
      fl = Vec3(-0.20, 1.38, 0.18), lShld = Vec3(-0.22, 1.45, 0.16),
      lElb = Vec3(0.02, 1.22, 0.24), fElb = Vec3(0.06, 1.28, 0.24)
    )
    val (t0, d0) = LiveHoldTracker.Empty.snap(closedSites)
    d0.pairs should contain(MagnetPair.ElbowUpperArm)

    // Follower's left hand lifts 48 cm away from Leader's shoulder while LeftRight stays close (CBL pass)
    val openPassSites = closedSites.updated(AttractorSite.FollowerLeftPalm, Vec3(0.26, 1.38, 0.18))
    val (_, d1) = t0.step(openPassSites, dtSeconds = 0.15)
    d1.pairs should not contain MagnetPair.FollowerLeftToLeaderShoulder
    d1.pairs should not contain MagnetPair.ElbowUpperArm
    d1.pairs should contain(MagnetPair.LeftRight)
  }

  test("returns invalid detection when fewer than 4 palms are present or coordinates are NaN") {
    val missing = Map(AttractorSite.LeaderLeftPalm -> Vec3(0, 1, 0), AttractorSite.FollowerRightPalm -> Vec3(0.1, 1, 0))
    LiveHoldDetector.classifyFrame(missing).valid shouldBe false

    val withNaN = openSites().updated(AttractorSite.LeaderLeftPalm, Vec3(Double.NaN, 1.0, 0.0))
    LiveHoldDetector.classifyFrame(withNaN).valid shouldBe false
  }

  test("MagnetSettings.effectivePairsFromAuto respects enabled, autoFromHold, and pairOverrides") {
    val auto = Set(MagnetPair.RightRight)
    MagnetSettings.Default.effectivePairsFromAuto(auto) shouldBe Set(MagnetPair.RightRight)
    MagnetSettings.Default.copy(enabled = false).effectivePairsFromAuto(auto) shouldBe Set.empty
    MagnetSettings.Default.copy(autoFromHold = false).effectivePairsFromAuto(auto) shouldBe Set.empty
    MagnetSettings.Default
      .copy(pairOverrides = Map(MagnetPair.RightRight -> false, MagnetPair.LeftLeft -> true))
      .effectivePairsFromAuto(auto) shouldBe Set(MagnetPair.LeftLeft)
  }

  /** PromptHMR Outside Turn, beat 0: Open / Both Hands. LR 7.1, RL 15.9, RR 18.2, LL 13.1 cm; scapula 49.7, shoulder 65.2,
    * elbow 68.4 cm. All four hands are close, so the crossed pairing is also within the palm threshold.
    */
  private val outsideTurnBothHands = openSites(
    ll = Vec3(0.00, 1.10, -0.07), fr = Vec3(0.071, 1.10, -0.07),
    lr = Vec3(0.00, 1.10,  0.07), fl = Vec3(0.159, 1.10,  0.07),
    lShld = Vec3(-0.60, 1.45, 0.30), fScap = Vec3(0.50, 1.34, 0.07),
    lElb = Vec3(-0.30, 1.25, 0.30), fElb = Vec3(0.384, 1.25, 0.30)
  )

  test("PromptHMR Outside Turn geometry (all four hands close) is Open / Both Hands, never CrossHands") {
    val d = LiveHoldDetector.classifyFrame(outsideTurnBothHands)
    d.position shouldBe Some(Position.Open)
    d.handHold shouldBe Some(HandHold.BothHands)
    d.pairs shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
  }

  test("a catalog Open label does not suppress a genuine embrace, and Outside Turn geometry stays Open") {
    // Embrace geometry that would otherwise be Closed, but the clip/bar is known to be Open.
    val closedSites = openSites(
      ll = Vec3(0.0, 1.12, -0.22), fr = Vec3(0.18, 1.12, -0.22),
      lr = Vec3(0.28, 1.34, 0.14), fScap = Vec3(0.32, 1.34, 0.04),
      fl = Vec3(-0.20, 1.38, 0.18), lShld = Vec3(-0.22, 1.45, 0.16),
      lElb = Vec3(0.02, 1.22, 0.24), fElb = Vec3(0.06, 1.28, 0.24)
    )
    // Unlabeled Library of Dance clips default to Open on the board even when the pose is HalfOpen.
    val (_, openLabeled) = LiveHoldTracker.Empty.snap(closedSites, knownPosition = Some(Position.Open))
    openLabeled.pairs should contain allOf (MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)

    val (_, closed) = LiveHoldTracker.Empty.snap(closedSites, knownPosition = Some(Position.Closed))
    closed.pairs should contain allOf (MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)

    // Outside Turn stays Open / Both Hands: its embrace distances are far, so geometry does not engage embrace magnets.
    val (_, outside) = LiveHoldTracker.Empty.snap(outsideTurnBothHands, knownPosition = Some(Position.Open))
    outside.position shouldBe Some(Position.Open)
    outside.handHold shouldBe Some(HandHold.BothHands)
    outside.pairs.intersect(LiveHoldDetector.EmbracePairs) shouldBe Set.empty
  }

  test("velocity release switches a separating held pair off before the static exit threshold and does not re-latch") {
    def lrAt(dist: Double) = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(dist, 1.10, -0.20))
    val (t0, d0) = LiveHoldTracker.Empty.snap(lrAt(0.12))
    d0.pairs shouldBe Set(MagnetPair.LeftRight)

    // Held and steady at 22 cm: stays on.
    val (t1, d1) = t0.step(lrAt(0.17), dtSeconds = 0.05)
    d1.pairs shouldBe Set(MagnetPair.LeftRight)
    val (t1b, d1b) = t1.step(lrAt(0.18), dtSeconds = 0.05)
    val (t1c, d1c) = t1b.step(lrAt(0.19), dtSeconds = 0.05)
    d1c.pairs shouldBe Set(MagnetPair.LeftRight)
    val (t1d, _) = t1c.step(lrAt(0.20), dtSeconds = 0.05)
    val (t1e, _) = t1d.step(lrAt(0.21), dtSeconds = 0.05)
    d1b.pairs shouldBe Set(MagnetPair.LeftRight)
    val (t2, d2) = t1e.step(lrAt(0.22), dtSeconds = 0.05)
    d2.pairs shouldBe Set(MagnetPair.LeftRight)

    // Separating ~0.8 m/s: 22 -> 26 -> 30 cm, still below the 38 cm exit threshold, yet released.
    val (t3, _)  = t2.step(lrAt(0.26), dtSeconds = 0.05)
    val (t4, d4) = t3.step(lrAt(0.30), dtSeconds = 0.05)
    d4.pairs shouldBe Set.empty

    // Still within the exit hysteresis at 31 cm and no longer separating: must NOT re-engage.
    val (t5, d5) = t4.step(lrAt(0.31), dtSeconds = 0.05)
    d5.pairs shouldBe Set.empty

    // Coming back within the enter distance re-engages.
    var tr = t5
    var dd = d5
    for _ <- 1 to 4 do
      val (nt, nd) = tr.step(lrAt(0.15), dtSeconds = 0.05)
      tr = nt
      dd = nd
    dd.pairs shouldBe Set(MagnetPair.LeftRight)
  }

  test("slow drift while held does not trigger a velocity release") {
    def lrAt(dist: Double) = openSites(ll = Vec3(0.0, 1.10, -0.20), fr = Vec3(dist, 1.10, -0.20))
    var tr = LiveHoldTracker.Empty.snap(lrAt(0.20))._1
    var dd = LiveHoldDetector.classifyFrame(lrAt(0.20))
    var dist = 0.20
    for _ <- 1 to 8 do
      dist += 0.005 // 0.10 m/s
      val (nt, nd) = tr.step(lrAt(dist), dtSeconds = 0.05)
      tr = nt
      dd = nd
      dd.pairs shouldBe Set(MagnetPair.LeftRight)
  }

  test("Cross-Body Inside Turn HalfOpen geometry engages embrace magnets despite a catalog Open label") {
    // Beat 0 after the outward shoulder shift: LR 8.1, RL 27.0, scapula 27.1, shoulder 33.2, elbow 22.5 cm.
    val sites = openSites(
      ll = Vec3(0.00, 1.10, -0.10), fr = Vec3(0.081, 1.10, -0.10),
      lr = Vec3(0.00, 1.20,  0.00), fl = Vec3(0.270, 1.20,  0.00),
      fScap = Vec3(0.271, 1.20, 0.00),
      lShld = Vec3(0.270, 1.20, 0.332),
      lElb = Vec3(0.00, 1.25, 0.20), fElb = Vec3(0.225, 1.25, 0.20)
    )
    val (_, d) = LiveHoldTracker.Empty.snap(sites, knownPosition = Some(Position.Open))
    d.position shouldBe Some(Position.HalfOpen)
    d.pairs should contain allOf (MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder, MagnetPair.ElbowUpperArm)
  }

  test("a lone scapula contact does not replace an Open Both Hands hold") {
    // Unlabeled Library of Dance Basic, beat 0: scapula 19.2 cm, shoulder 39.1 cm, LR 5.8, RL 24.6.
    val sites = openSites(
      ll = Vec3(0.00, 1.10, -0.12), fr = Vec3(0.058, 1.10, -0.12),
      lr = Vec3(0.00, 1.10,  0.12), fl = Vec3(0.246, 1.10,  0.12),
      fScap = Vec3(0.192, 1.10, 0.12),
      lShld = Vec3(0.246, 1.10, 0.511),
      lElb = Vec3(0.00, 1.25, 0.30), fElb = Vec3(0.179, 1.25, 0.30)
    )
    val (_, d) = LiveHoldTracker.Empty.snap(sites, knownPosition = Some(Position.Open))
    d.position shouldBe Some(Position.Open)
    d.handHold shouldBe Some(HandHold.BothHands)
    d.pairs shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
  }

  test("Open, Left-Right board label keeps only the LeftRight magnet") {
    val live = Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    val aligned = LiveHoldDetector.alignWithTable(live, Some(Position.Open), Some(Position.Open), Some(HandHold.LeftRight))
    aligned shouldBe Set(MagnetPair.LeftRight)
    LiveHoldDetector.alignWithTable(live, Some(Position.Open), Some(Position.Open), Some(HandHold.RightLeft)) shouldBe Set(MagnetPair.RightLeft)
    LiveHoldDetector.alignWithTable(live, Some(Position.Open), Some(Position.Open), Some(HandHold.BothHands)) shouldBe live
    LiveHoldDetector.alignWithTable(
      Set(MagnetPair.RightRight, MagnetPair.LeftLeft),
      Some(Position.Open),
      Some(Position.Open),
      Some(HandHold.RightRight)
    ) shouldBe Set(MagnetPair.RightRight)
  }

  test("a genuine HalfOpen embrace stays on when the catalog label is Open, Left-Right") {
    val live = Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.ElbowUpperArm,
      MagnetPair.LeftRight,
      MagnetPair.RightLeft
    )
    val aligned = LiveHoldDetector.alignWithTable(live, Some(Position.HalfOpen), Some(Position.Open), Some(HandHold.LeftRight))
    aligned shouldBe Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.ElbowUpperArm,
      MagnetPair.LeftRight
    )
  }

  test("Open labels never keep embrace magnets when the live pose is Open") {
    val live = Set(MagnetPair.LeftRight, MagnetPair.RightLeft, MagnetPair.LeaderRightToFollowerScapula)
    LiveHoldDetector.alignWithTable(live, Some(Position.Open), Some(Position.Open), Some(HandHold.LeftRight)) shouldBe Set(MagnetPair.LeftRight)
  }


  test("annotated single-hand hold gates palm magnets even when bar position is unset") {
    val live = Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
    LiveHoldDetector.alignWithTable(live, Some(Position.Open), None, Some(HandHold.LeftRight)) shouldBe Set(MagnetPair.LeftRight)
    LiveHoldDetector.alignWithTable(live, Some(Position.Open), None, Some(HandHold.RightLeft)) shouldBe Set(MagnetPair.RightLeft)
    LiveHoldDetector.alignWithTable(
      Set(MagnetPair.RightRight, MagnetPair.LeftLeft),
      Some(Position.Open),
      None,
      Some(HandHold.RightRight)
    ) shouldBe Set(MagnetPair.RightRight)
  }

  test("alignWithTable never combines embrace magnets with a conflicting right-hand palm pair") {
    val live = Set(
      MagnetPair.LeaderRightToFollowerScapula,
      MagnetPair.FollowerLeftToLeaderShoulder,
      MagnetPair.ElbowUpperArm,
      MagnetPair.RightRight
    )
    val aligned = LiveHoldDetector.alignWithTable(live, Some(Position.HalfOpen), Some(Position.Open), Some(HandHold.RightRight))
    aligned should not contain MagnetPair.RightRight
    aligned should contain allOf (MagnetPair.LeaderRightToFollowerScapula, MagnetPair.FollowerLeftToLeaderShoulder)
  }
