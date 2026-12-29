package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class MotionFootprintsSpec extends AnyFunSuite with Matchers:
  private def fp(d: Dancer, f: Foot, k: Int, c: Vec2): Footprint =
    Footprint(d, f, Vector(MotionFootprints.countOf(k)), Vector(k), c, 0.0, FootContact.Whole, FootprintStatus.Planned,
      Vector(FootprintKey("BasicStep", Timing.On1, d, Math.floorMod(k, 8))))

  test("relocate moves every footprint under the sole of its foot at its landing beat and keeps the rest"):
    val prints = Vector(fp(Dancer.Leader, Foot.Left, 1, Vec2(0, 0)), fp(Dancer.Follower, Foot.Right, 2, Vec2(1, 1)))
    val moved = MotionFootprints.relocate(prints, (d, f, k) =>
      if d == Dancer.Leader then Some(SoleMark(Vec2(0.5, 0.25), 1.0)) else None)
    moved(0).center shouldBe Vec2(0.5, 0.25)
    moved(0).yaw shouldBe 1.0
    moved(0).beats shouldBe Vector(1)
    moved(1) shouldBe prints(1)

  test("the video-driven Basic Step soles lie ahead of the ankles, on the floor, for both clothed and bare feet"):
    for clothed <- Seq(true, false); k <- 0 until 32 do
      val soles = MotionFootprints.videoBasicStepSoles(VideoBasicStep.default, k * 8.0 / 32, clothed)
      soles.size shouldBe 4
      val (l, f) = VideoBasicStep.default.frames(k * 8.0 / 32)
      for (dancer, frame, sk) <- Seq((Dancer.Leader, l, SmplxNeutral.Leader), (Dancer.Follower, f, SmplxNeutral.Follower)) do
        val j = SmplxRetarget.joints(sk, SmplxGrounding.grounded(sk, frame.pose))
        for foot <- Seq(Foot.Left, Foot.Right) do
          val side  = if foot == Foot.Left then "Left" else "Right"
          val ankle = Vec3.toWorld(frame.placement, j(sk.index(side + "Foot")))
          val m     = soles((dancer, foot))
          val dist  = (m.center - Vec2(ankle.x, ankle.z)).length
          dist should be > 0.01
          dist should be < 0.16
          math.abs(m.soleY) should be < 0.12

  test("the video-driven soles follow the captured spacing, not the closed-position DSL spacing"):
    val soles = MotionFootprints.videoBasicStepSoles(VideoBasicStep.default, 0.0, clothed = true)
    val lm = (soles((Dancer.Leader, Foot.Left)).center + soles((Dancer.Leader, Foot.Right)).center) * 0.5
    val fm = (soles((Dancer.Follower, Foot.Left)).center + soles((Dancer.Follower, Foot.Right)).center) * 0.5
    (lm - fm).length should be > 0.3
    (lm - fm).length should be < 0.7

  /** A travelling capture: every count both feet move 0.2 m along +z, dancers apart. */
  private def travel(d: Dancer, f: Foot, k: Int): SoleMark =
    val x = (if d == Dancer.Leader then -0.3 else 0.3) + (if f == Foot.Left then 0.08 else -0.08)
    SoleMark(Vec2(x, 0.2 * k), 0.0, if f == Foot.Right then 0.0 else 0.02)

  test("captured footprints: only the one 8-count on screen, both feet of both dancers, no pause counts 4/8, stance on last step"):
    val prints = MotionFootprints.captured("Crossbody Lead", 3.2, travel)
    prints.map(_.dancer).distinct.size shouldBe 2
    prints.map(_.foot).distinct.size shouldBe 2
    prints.count(_.stance) shouldBe 2
    // On pause count 4 (beat 3.2), no count 4 or 8 footprint is emitted; stance stays on count 3 (Leader Left, Follower Right)
    prints.flatMap(_.counts) should not contain 4
    prints.flatMap(_.counts) should not contain 8
    prints.find(p => p.dancer == Dancer.Leader && p.stance).map(_.foot) shouldBe Some(Foot.Left)
    prints.find(p => p.dancer == Dancer.Follower && p.stance).map(_.foot) shouldBe Some(Foot.Right)
    prints.forall(p => p.keys.forall(_.figure == "Crossbody Lead")) shouldBe true
    // every mark belongs to the first bar (beats 0..7)
    prints.flatMap(_.beats).foreach(k => (k >= 0 && k <= 7) shouldBe true)
    // in the second bar only beats 8..15
    val bar2 = MotionFootprints.captured("Crossbody Lead", 11.4, travel)
    bar2.flatMap(_.beats).foreach(k => (k >= 8 && k <= 15) shouldBe true)
    // a foot that stays on one spot is one mark with several counts
    val still = MotionFootprints.captured("Crossbody Lead", 3.2, (d, f, _) => SoleMark(Vec2(if d == Dancer.Leader then -0.3 else 0.3, 0), 0))
    still.size should be <= 6
    still.groupBy(p => (p.dancer, p.foot)).values.foreach(_.size shouldBe 1) // one mark per foot on its spot

  test("captured footprints: danced steps are completed and strong, upcoming steps planned, clearer the nearer"):
    val prints = MotionFootprints.captured("Crossbody Lead", 3.2, travel).filterNot(_.stance)
    val done   = prints.filter(_.status == FootprintStatus.Completed)
    val coming = prints.filter(_.status == FootprintStatus.Planned)
    done should not be empty
    coming should not be empty
    done.foreach(p => p.beats.foreach(_ should be <= 3))
    coming.foreach(p => p.beats.foreach(_ should be > 3))
    done.foreach(_.strength shouldBe MotionFootprints.CompletedStrength)
    coming.foreach(FootprintStyle.outlineOnly(_) shouldBe true) // upcoming: outline only, completed: filled
    // nearer future = stronger outline
    val byAhead = coming.map(p => (p.beats.filter(_ > 3).min - 3, p.strength)).sortBy(_._1)
    byAhead.sliding(2).foreach(w => if w.size == 2 && w(1)._1 > w(0)._1 then w(1)._2 should be < w(0)._2)
    MotionFootprints.upcomingStrength(1) should be > MotionFootprints.upcomingStrength(4)
    FootprintStyle.outlineOnly(coming.head) shouldBe true
    FootprintStyle.outlineOnly(done.head) shouldBe false
    MotionFootprints.barBeats(3.2) shouldBe Vector.range(0, 8)
    MotionFootprints.barBeats(11.4) shouldBe Vector.range(8, 16)

  test("captured footprints before the first dance beat are all planned"):
    val prints = MotionFootprints.captured("Crossbody Lead", -0.5, (_, _, _) => SoleMark(Vec2(0, 0), 0))
    prints.forall(_.status == FootprintStatus.Planned) shouldBe true
    prints.exists(_.stance) shouldBe false

  test("count labels cycle 1..8"):
    MotionFootprints.countOf(0) shouldBe 1
    MotionFootprints.countOf(7) shouldBe 8
    MotionFootprints.countOf(8) shouldBe 1
    MotionFootprints.countOf(-1) shouldBe 8

  test("relocate splits merged DSL footprints when their real video soles diverge by >= SameSpot"):
    // Merged footprint for counts 2 and 7 (beats 1 and 6), which in real video land 17 cm apart
    val merged = Footprint(Dancer.Leader, Foot.Right, Vector(7, 2), Vector(6, 1), Vec2(0, 0), 0.0,
      FootContact.Whole, FootprintStatus.Completed,
      Vector(FootprintKey("BasicStep", Timing.On1, Dancer.Leader, 6), FootprintKey("BasicStep", Timing.On1, Dancer.Leader, 1)),
      stance = true)
    val soles: Map[Int, SoleMark] = Map(
      1 -> SoleMark(Vec2(-0.055, 0.126), 1.43),
      6 -> SoleMark(Vec2(-0.222, 0.130), 1.22)
    )
    val out = MotionFootprints.relocate(Vector(merged), (_, _, k) => soles.get(k), landedBeat = Some(1))
    out.size shouldBe 2
    val c2 = out.find(_.beats.contains(1)).get
    val c7 = out.find(_.beats.contains(6)).get
    c2.center shouldBe Vec2(-0.055, 0.126)
    c2.stance shouldBe true
    c7.center shouldBe Vec2(-0.222, 0.130)
    c7.stance shouldBe false

  test("captured footprints snap stance mark center and yaw to the live sole at the landed beat"):
    val soles: Map[(Dancer, Foot, Int), SoleMark] = Map(
      (Dancer.Leader, Foot.Left, 0)  -> SoleMark(Vec2(0.0, 0.0), 0.0, 0.0),
      (Dancer.Leader, Foot.Right, 0) -> SoleMark(Vec2(0.2, 0.0), 0.0, 0.02),
      (Dancer.Leader, Foot.Left, 1)  -> SoleMark(Vec2(0.02, 0.01), 0.45, 0.0), // pivoted +25 deg within SameSpot
      (Dancer.Leader, Foot.Right, 1) -> SoleMark(Vec2(0.2, 0.3), 0.0, 0.03)
    )
    val prints = MotionFootprints.captured("Crossbody Lead", 1.0,
      (d, f, k) => soles.getOrElse((d, f, k), SoleMark(Vec2(0, 0), 0.0, 0.05)))
    val stance = prints.find(p => p.dancer == Dancer.Leader && p.stance).get
    stance.foot shouldBe Foot.Left
    stance.center shouldBe Vec2(0.02, 0.01)
    stance.yaw shouldBe 0.45

  test("captured footprints emit ZERO footprints on pause/Neutral counts 4 and 8 even when feet move or landed on 4/8"):
    for beat <- Seq(0.0, 3.2, 7.2) do
      val prints = MotionFootprints.captured("Spot Turn", beat, travel)
      prints.flatMap(_.counts) should not contain 4
      prints.flatMap(_.counts) should not contain 8

  test("captured footprints emit strictly ONE foot per dancer on Count 1 (never two feet labeled 1)"):
    // Even when Leader's Right foot has lower soleY on beat 0, Leader gets strictly ONE footprint labeled 1 (Left)
    val prints = MotionFootprints.captured("Spot Turn", 0.0, travel)
    val leaderCount1 = prints.filter(p => p.dancer == Dancer.Leader && p.counts.contains(1))
    val followerCount1 = prints.filter(p => p.dancer == Dancer.Follower && p.counts.contains(1))
    leaderCount1.size shouldBe 1
    leaderCount1.head.foot shouldBe Foot.Left
    followerCount1.size shouldBe 1
    followerCount1.head.foot shouldBe Foot.Right

  test("countStepResolver respects ML predictions and board edits (Neutral removes footprint, Foot switch moves footprint)"):
    val ml = StepClassifierBundle(predictions = Map(
      ("Spot Turn", Dancer.Leader, 1, 1) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 1, "Step", Some(Foot.Left), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 2) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 2, "Rock", Some(Foot.Right), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 3) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 3, "Step", Some(Foot.Left), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 4) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 4, "Pause", None, None, 1.0),
      ("Spot Turn", Dancer.Leader, 1, 5) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 5, "Step", Some(Foot.Right), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 6) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 6, "Rock", Some(Foot.Left), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 7) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 7, "Step", Some(Foot.Right), None, 0.99),
      ("Spot Turn", Dancer.Leader, 1, 8) -> StepPrediction("Spot Turn", Dancer.Leader, 1, 8, "Pause", None, None, 1.0)
    ))
    val basePrints = MotionFootprints.captured("Spot Turn", 2.0, travel,
      countStep = MotionFootprints.countStepResolver("Spot Turn", mlBundle = ml))
    val baseLeader = basePrints.filter(_.dancer == Dancer.Leader)
    baseLeader.flatMap(_.counts).sorted shouldBe Vector(1, 2, 3, 5, 6, 7)
    baseLeader.find(_.counts.contains(2)).map(_.foot) shouldBe Some(Foot.Right)

    // Board edit: mark count 3 as Neutral/Pause and switch count 2 from Right to Left
    val lEdits = LeaderboardEdits.Empty
      .set("Spot Turn", LeaderboardRowKey(1, 3), LeaderboardRowEdit(category = Some("Pause")))
      .set("Spot Turn", LeaderboardRowKey(1, 2), LeaderboardRowEdit(foot = Some(Some(Foot.Left))))
    val editedPrints = MotionFootprints.captured("Spot Turn", 2.0, travel,
      countStep = MotionFootprints.countStepResolver("Spot Turn", leaderEdits = lEdits, mlBundle = ml))
    val editedLeader = editedPrints.filter(_.dancer == Dancer.Leader)
    editedLeader.flatMap(_.counts) should not contain 3
    editedLeader.flatMap(_.counts) should not contain 4
    editedLeader.flatMap(_.counts) should not contain 8
    editedLeader.find(_.counts.contains(2)).map(_.foot) shouldBe Some(Foot.Left)

  test("footSoleMarkFromVertices recovers true shoe yaw and center despite skewed ankle->toe bone vector"):
    // Construct an elongated shoe box (26 cm long along +z_local, 9 cm wide along x_local) rotated by trueYaw
    for trueYawDeg <- Seq(0.0, 90.0, -75.0, 165.0, -170.0) do
      val trueYaw = math.toRadians(trueYawDeg)
      val cx0 = 0.35
      val cz0 = -0.18
      val pts = for
        along <- Seq(-0.13, -0.06, 0.0, 0.06, 0.13)
        across <- Seq(-0.045, 0.0, 0.045)
        y <- Seq(0.002, 0.04)
      yield
        val fx = math.sin(trueYaw)
        val fz = math.cos(trueYaw)
        val x = cx0 + along * fx + across * -fz
        val z = cz0 + along * fz + across * fx
        (x, y, z)
      // Simulate SMPL-X +20 deg skewed ankle->toe reference vector
      val skewedYaw = trueYaw + math.toRadians(20.0)
      val ankle = Vec3(cx0 - 0.08 * math.sin(skewedYaw), 0.09, cz0 - 0.08 * math.cos(skewedYaw))
      val toe   = Vec3(cx0 + 0.08 * math.sin(skewedYaw), 0.02, cz0 + 0.08 * math.cos(skewedYaw))
      val mark  = MotionFootprints.footSoleMarkFromVertices(pts.toIndexedSeq, Some(ankle), Some(toe))
      (mark.center - Vec2(cx0, cz0)).length should be < 1e-6
      val dyaw = math.atan2(math.sin(mark.yaw - trueYaw), math.cos(mark.yaw - trueYaw))
      math.abs(math.toDegrees(dyaw)) should be < 0.01
      mark.soleY shouldBe 0.002 +- 1e-6

  test("stanceSoleAtBeat snaps a mid-swing foot forward to its landed ground-contact stance (never back to prior stance)"):
    val fps = 30.0
    val spc = 0.31
    // Frames 0..26: prior stance at (0.0, 0.0), yaw = 0.0
    // Frames 27..35: swing across beat at frame 30 (t = 1.0 s) towards (0.40, 0.0), yaw = 0.5
    // Frames 36..49: planted stance at (0.40, 0.0), yaw = 0.5, soleY = 0.0
    val samples = Vector.tabulate(50) { f =>
      if f <= 26 then SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
      else if f < 36 then
        val u = (f - 26).toDouble / 10.0
        SoleMark(Vec2(0.40 * u, 0.0), 0.5 * u, 0.03 * math.sin(math.Pi * u))
      else SoleMark(Vec2(0.40, 0.0), 0.5, 0.0)
    }
    val stance = MotionFootprints.stanceSoleAtBeat(samples, fps, beatTime = 1.0, secondsPerCount = spc)
    (stance.center - Vec2(0.40, 0.0)).length should be < 0.005
    math.abs(stance.yaw - 0.5) should be < 0.01
    stance.soleY should be < 0.005

  test("stanceSoleAtBeat averages stationary plateau with circular yaw across +-pi wraparound"):
    val fps = 30.0
    val samples = Vector.tabulate(40) { f =>
      val yaw = if f % 2 == 0 then math.Pi - 0.02 else -math.Pi + 0.02
      SoleMark(Vec2(0.25, -0.10), yaw, 0.001)
    }
    val stance = MotionFootprints.stanceSoleAtBeat(samples, fps, beatTime = 0.6, secondsPerCount = 0.31)
    (stance.center - Vec2(0.25, -0.10)).length should be < 1e-6
    val dyaw = math.atan2(math.sin(stance.yaw - math.Pi), math.cos(stance.yaw - math.Pi))
    math.abs(dyaw) should be < 0.02

  test("captured footprints in Auto mode always emit all 6 active counts (1,2,3,5,6,7) including in-place rock steps"):
    // Simulate a Basic Step where rock steps (counts 2 and 6) move < StepDistance (0 cm)
    def basicAuto(d: Dancer, f: Foot, k: Int): SoleMark =
      val c = MotionFootprints.countOf(k)
      val x = (if d == Dancer.Leader then -0.2 else 0.2) + (if f == Foot.Left then 0.08 else -0.08)
      val z = (d, f, c) match
        case (Dancer.Leader, Foot.Left, 1)    => 0.25
        case (Dancer.Leader, Foot.Right, 5)   => -0.25
        case (Dancer.Follower, Foot.Right, 1) => -0.25
        case (Dancer.Follower, Foot.Left, 5)  => 0.25
        case _                                => 0.0
      SoleMark(Vec2(x, z), 0.0, 0.0)
    val prints = MotionFootprints.captured("BasicStep", 0.0, basicAuto)
    val lCounts = prints.filter(_.dancer == Dancer.Leader).flatMap(_.counts).distinct.sorted
    val fCounts = prints.filter(_.dancer == Dancer.Follower).flatMap(_.counts).distinct.sorted
    lCounts shouldBe Vector(1, 2, 3, 5, 6, 7)
    fCounts shouldBe Vector(1, 2, 3, 5, 6, 7)

  test("captured footprints mark the active stepping foot as stance when grounded within GroundedStanceTolerance"):
    // Leader steps Right on count 5 (beat 4) with soleY = +0.004 m while Left stands at soleY = -0.011 m (1.5 cm diff <= 2.0 cm)
    def soles(d: Dancer, f: Foot, k: Int): SoleMark =
      val c = MotionFootprints.countOf(k)
      (d, f, c) match
        case (Dancer.Leader, Foot.Left, _)  => SoleMark(Vec2(-0.35, -0.09), 1.5, -0.011)
        case (Dancer.Leader, Foot.Right, 5) => SoleMark(Vec2(-0.78, -0.05), 1.05, 0.004)
        case (Dancer.Leader, Foot.Right, _) => SoleMark(Vec2(-0.15, 0.12), 1.5, -0.009)
        case _                              => SoleMark(Vec2(0.3, 0.0), -1.5, 0.0)
    val prints = MotionFootprints.captured("BasicStep", 4.0, soles)
    val lStance = prints.find(p => p.dancer == Dancer.Leader && p.stance).get
    lStance.foot shouldBe Foot.Right
    lStance.counts should contain (5)

  test("steppingStanceSoleAtBeat rescues a late-departing stepping foot to its post-step landed position and yaw"):
    // 30 fps, spc = 0.40 s (12 frames per count). Beat tick at t = 0.40 s (frame 12).
    // Foot is still resting on the previous spot (0, 0, yaw = 0) through frame 14, then lifts and moves
    // rapidly across frames 15..18 to land and settle at (0.30, 0.15, yaw = 0.8) on frames 19..24.
    val fps = 30.0
    val samples = (0 to 25).map { f =>
      if f <= 14 then SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
      else if f < 19 then
        val u = (f - 14).toDouble / 5.0
        SoleMark(Vec2(0.30 * u, 0.15 * u), 0.8 * u, 0.06 * math.sin(math.Pi * u))
      else SoleMark(Vec2(0.30, 0.15), 0.8, 0.0)
    }
    val prev = SoleMark(Vec2(0.0, 0.0), 0.0, 0.0)
    val base = MotionFootprints.stanceSoleAtBeat(samples, fps, beatTime = 0.40, secondsPerCount = 0.40)
    val stepped = MotionFootprints.steppingStanceSoleAtBeat(samples, fps, beatTime = 0.40, secondsPerCount = 0.40, prevMark = Some(prev))
    // Without stepping awareness, stanceSoleAtBeat snaps to the pre-step spot
    (base.center - prev.center).length should be < 0.02
    // With stepping awareness, steppingStanceSoleAtBeat lands on the post-step spot and yaw
    (stepped.center - Vec2(0.30, 0.15)).length should be < 0.02
    math.abs(stepped.yaw - 0.8) should be < 0.05

  test("steppingStanceSoleAtBeat keeps a genuinely stationary foot unchanged"):
    val fps = 30.0
    val samples = Vector.fill(26)(SoleMark(Vec2(0.10, -0.05), 0.25, 0.0))
    val prev = SoleMark(Vec2(0.10, -0.05), 0.25, 0.0)
    val res = MotionFootprints.steppingStanceSoleAtBeat(samples, fps, beatTime = 0.40, secondsPerCount = 0.40, prevMark = Some(prev))
    res shouldBe MotionFootprints.stanceSoleAtBeat(samples, fps, beatTime = 0.40, secondsPerCount = 0.40)

  test("captured footprints with steppingSoleAt align the decoded stepping foot and preserve count 1 when beat is bar start"):
    def baseSoles(d: Dancer, f: Foot, k: Int): SoleMark =
      val x = (if d == Dancer.Leader then -0.2 else 0.2) + (if f == Foot.Left then 0.08 else -0.08)
      SoleMark(Vec2(x, 0.0), 0.0, 0.0)
    val refined: (Dancer, Foot, Int, SoleMark) => SoleMark = (d, f, k, prev) =>
      if d == Dancer.Leader && f == Foot.Right && k == 1 then SoleMark(Vec2(prev.center.x, 0.35), 0.6, 0.0)
      else baseSoles(d, f, k)
    val prints = MotionFootprints.captured("BasicStep", 0.0, baseSoles, steppingSoleAt = Some(refined))
    // Count 1 is marked stance = true at beat 0.0, yet remains present in prints for both dancers
    prints.filter(p => p.dancer == Dancer.Leader && p.beats.contains(0)).map(_.foot) shouldBe Vector(Foot.Left)
    prints.filter(p => p.dancer == Dancer.Follower && p.beats.contains(0)).map(_.foot) shouldBe Vector(Foot.Right)
    // Count 2 (beat 1, Leader Right) uses the refined landed position and yaw
    val c2 = prints.find(p => p.dancer == Dancer.Leader && p.beats.contains(1)).get
    c2.center.z shouldBe 0.35 +- 1e-6
    c2.yaw shouldBe 0.6 +- 1e-6
