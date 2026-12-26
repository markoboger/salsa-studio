package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class LeaderboardSpec extends AnyFunSuite with Matchers:

  test("LeaderboardLayout.leftOf places the whiteboard cleanly to the left of the Video Wall with no overlap") {
    for aspect <- Seq(4.0 / 3.0, 16.0 / 9.0, 21.0 / 9.0) do
      val wall  = VideoWallLayout.parallelToSlot(aspect = aspect)
      val board = LeaderboardLayout.leftOf(wall)
      board.yaw shouldBe wall.yaw
      board.normal shouldBe wall.normal
      board.center.z shouldBe (wall.center.z +- 1e-9)
      val wallLeftX = wall.center.x - wall.width / 2
      board.rightEdge.x shouldBe (wallLeftX - LeaderboardLayout.GapToVideoWall +- 1e-9)
      board.rightEdge.x should be < wallLeftX
      board.bottom shouldBe (LeaderboardLayout.DefaultBottom +- 1e-9)
  }

  test("CameraPreset.leaderboardPose frames both 45-deg wings straight-on for desktop and mobile aspects") {
    for board <- Seq(LeaderboardLayout.Default, LeaderboardLayout.FollowerDefault); aspect <- Seq(16.0 / 10.0, 16.0 / 9.0, 390.0 / 844.0) do
      val pose = CameraPreset.leaderboardPose(board, fovDegrees = 45.0, aspect = aspect)
      pose.target shouldBe board.center
      pose.position.y shouldBe (board.center.y +- 1e-9)
      val diff = pose.position - board.center
      val dist = diff.length
      dist should be > 0.5
      (diff * (1.0 / dist)).x shouldBe (board.normal.x +- 1e-9)
      (diff * (1.0 / dist)).z shouldBe (board.normal.z +- 1e-9)
      val vHalf = math.toRadians(45.0) / 2
      val hHalf = math.atan(math.tan(vHalf) * aspect)
      (board.height / 2) should be < dist * math.tan(vHalf)
      (board.width / 2) should be < dist * math.tan(hHalf)
  }

  test("LeaderboardTable.fromTimeline builds Leader-only rows for BasicStep with Step/Rock/Pause defaults") {
    val tl    = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val table = LeaderboardTable.fromTimeline(tl, activeBeat = Some(1))
    table.figureName shouldBe "BasicStep"
    table.rows.size shouldBe 8
    table.rows.map(_.count) shouldBe Vector(1, 2, 3, 4, 5, 6, 7, 8)
    table.rows.map(_.category) shouldBe Vector("Step", "Rock", "Step", "Pause", "Step", "Rock", "Step", "Pause")
    table.rows.map(_.footLabel) shouldBe Vector("L", "R", "L", "\u2014", "R", "L", "R", "\u2014")
    table.rows.map(_.expectedFootLabel) shouldBe Vector("L", "R", "L", "\u2014", "R", "L", "R", "\u2014")
    table.rows.foreach(_.ruleStatus shouldBe LeaderboardRuleStatus.Valid)
    table.exceptions shouldBe empty
    table.activeBar shouldBe 1
    table.activeCount shouldBe 2
    table.isActive(table.rows(1)) shouldBe true
    table.isActive(table.rows(0)) shouldBe false
  }

  test("LeaderboardTable surfaces DSL .asException and flags FootstepRule violations") {
    val baseTl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val customSteps: Vector[Option[Step]] = Vector(
      Some(RF.forward),          // 1: wrong foot (expected L) -> FlaggedOtherFoot
      Some(LF.rock.asException), // 2: explicit DSL exception -> Exception
      Some(LF.back),             // 3: valid L
      Some(RF.inPlace),          // 4: pause count step -> FlaggedPauseCount
      Some(RF.back),             // 5: valid R
      Some(LF.rock),             // 6: valid L
      Some(RF.forward),          // 7: valid R
      None                       // 8: pause
    )
    val tl = baseTl.copy(figureName = "RuleCheck", frames = baseTl.frames.zip(customSteps).map { (f, s) =>
      f.copy(leader = f.leader.copy(step = s))
    })
    val table = LeaderboardTable.fromTimeline(tl)
    table.rows(0).ruleStatus shouldBe LeaderboardRuleStatus.FlaggedOtherFoot
    table.rows(1).ruleStatus shouldBe LeaderboardRuleStatus.Exception
    table.rows(1).exception shouldBe true
    table.rows(2).ruleStatus shouldBe LeaderboardRuleStatus.Valid
    table.rows(3).ruleStatus shouldBe LeaderboardRuleStatus.FlaggedPauseCount
    table.flaggedCount shouldBe 2
    table.exceptionCount shouldBe 1
    table.exceptions.map(_.count) shouldBe Vector(1, 2, 4)
  }

  test("LeaderboardTable.fromCaptured keeps only Leader footprints & reviews and shows flagged counts") {
    val leaderValid = Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(0, 0), 0.0, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val followerOnly = Footprint(Dancer.Follower, Foot.Right, Vector(2), Vector(1), Vec2(0, 0), 0.0, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val leaderFlag = FootstepReview(Dancer.Leader, Foot.Right, 3, 4, 3, None, FootstepReviewReason.PauseCount)
    val followerFlag = FootstepReview(Dancer.Follower, Foot.Left, 4, 5, 4, Some(Foot.Left), FootstepReviewReason.OtherFoot)
    val table = LeaderboardTable.fromCaptured(
      figureName = "Crossbody Lead",
      totalCounts = 8,
      prints = Vector(leaderValid, followerOnly),
      reviews = Vector(leaderFlag, followerFlag),
      activeBeat = Some(3)
    )
    table.rows.size shouldBe 8
    table.rows(0).foot shouldBe Some(Foot.Left)
    table.rows(0).ruleStatus shouldBe LeaderboardRuleStatus.Valid
    // Follower-only count 2 must not appear as a Leader step
    table.rows(1).foot shouldBe None
    // Leader pause-count flag on count 4 appears as FlaggedPauseCount
    table.rows(3).foot shouldBe Some(Foot.Right)
    table.rows(3).ruleStatus shouldBe LeaderboardRuleStatus.FlaggedPauseCount
    // Follower flag on count 5 does not pollute Leader table
    table.rows(4).foot shouldBe None
    table.activeCount shouldBe 4
  }

  test("free-text custom categories, foot/exception/note edits, persistence round-trip, and reset") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val e1 = LeaderboardEdits.Empty
      .set("BasicStep", LeaderboardRowKey(1, 2), LeaderboardRowEdit(category = Some("Heel Twist"), note = Some("open hip")))
      .set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(foot = Some(Some(Foot.Right)), exception = Some(true)))
      .set("BasicStep", LeaderboardRowKey(1, 4), LeaderboardRowEdit(category = Some("Slide"), foot = Some(Some(Foot.Left))))

    val decoded = LeaderboardEdits.decode(LeaderboardEdits.encode(e1))
    decoded shouldBe e1

    val table = LeaderboardTable.fromTimeline(tl, decoded)
    table.hasEdits shouldBe true
    table.rows(1).category shouldBe "Heel Twist"
    table.rows(1).note shouldBe "open hip"
    table.rows(0).foot shouldBe Some(Foot.Right)
    table.rows(0).exception shouldBe true
    table.rows(0).ruleStatus shouldBe LeaderboardRuleStatus.Exception
    table.rows(3).category shouldBe "Slide"
    table.rows(3).ruleStatus shouldBe LeaderboardRuleStatus.FlaggedPauseCount

    // Custom categories appear in suggestions alongside built-ins
    table.categorySuggestions should contain allOf ("Step", "Rock", "Pause", "Tap", "Tipp", "Heel Twist", "Slide")

    // Exception predicate affects Leader count 1 only, not Follower
    val pred = decoded.exceptionPredicate("BasicStep")
    pred(Dancer.Leader, 1) shouldBe true
    pred(Dancer.Follower, 1) shouldBe false

    // Reset restores figure defaults
    val reset = decoded.resetFigure("BasicStep")
    reset.hasEdits("BasicStep") shouldBe false
    val afterReset = LeaderboardTable.fromTimeline(tl, reset)
    afterReset.hasEdits shouldBe false
    afterReset.rows(1).category shouldBe "Rock"
    afterReset.rows(0).foot shouldBe Some(Foot.Left)
  }


  test("the Leaderboard is a second wall on the left: turned 90 degrees at the left end of the yellow slot line") {
    val b = LeaderboardLayout.onLeftWall()
    b.yaw shouldBe (math.Pi / 2 +- 1e-12)
    b.normal.x shouldBe (1.0 +- 1e-9)
    b.normal.z shouldBe (0.0 +- 1e-9)
    b.center.x shouldBe (-(LeaderboardLayout.SlotHalfLength + LeaderboardLayout.LeftWallGap) +- 1e-9)
    b.center.z shouldBe 0.0
    // perpendicular to the video wall, in front of it and beyond the slot's left end
    val wall = VideoWallLayout.Default
    (b.normal.x * wall.normal.x + b.normal.z * wall.normal.z) shouldBe (0.0 +- 1e-9)
    math.min(b.leftEdge.z, b.rightEdge.z) should be > wall.center.z
    b.center.x should be < (wall.center.x - wall.width / 2)
    b.center.x should be < -LeaderboardLayout.SlotHalfLength
  }

  test("the Leaderboard camera looks straight at the left wall from inside the room") {
    val b = LeaderboardLayout.onLeftWall()
    for aspect <- Seq(16.0 / 9.0, 390.0 / 844.0) do
      val p = CameraPreset.leaderboardPose(b, 45.0, aspect)
      p.target shouldBe b.center
      p.position.x should be > b.center.x + 1.0
      p.position.z shouldBe (0.0 +- 1e-9)
      p.position.y shouldBe (b.center.y +- 1e-9)
  }

  test("Turn: a category of its own, default 0 degrees on steps, editable, persisted, reset") {
    LeaderboardCategory.BuiltIn should contain allOf ("Step", "Turn", "Rock", "Pause", "Tap", "Tipp")
    LeaderboardCategory.describe("Turn") should include ("floor")
    LeaderboardCategory.describe("Step") should include ("air")
    LeaderboardTurn.parse("90") shouldBe Some(Some(90.0))
    LeaderboardTurn.parse(" -90\u00b0 ") shouldBe Some(Some(-90.0))
    LeaderboardTurn.parse("") shouldBe Some(None)
    LeaderboardTurn.parse("abc") shouldBe None
    LeaderboardTurn.label(Some(180.0)) shouldBe "180\u00b0"
    LeaderboardTurn.label(None) shouldBe "\u2014"
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val plain = LeaderboardTable.fromTimeline(tl)
    plain.rows.map(_.turn) shouldBe Vector(Some(0.0), Some(0.0), Some(0.0), None, Some(0.0), Some(0.0), Some(0.0), None)
    val e = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 5), LeaderboardRowEdit(category = Some("Turn"), turn = Some(Some(-90.0))))
      .set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(turn = Some(None)))
    val d = LeaderboardEdits.decode(LeaderboardEdits.encode(e))
    d shouldBe e
    val t = LeaderboardTable.fromTimeline(tl, d)
    t.rows(4).category shouldBe "Turn"
    t.rows(4).turn shouldBe Some(-90.0)
    t.rows(4).turnLabel shouldBe "-90\u00b0"
    t.rows(0).turn shouldBe None
    LeaderboardTable.fromTimeline(tl, d.resetFigure("BasicStep")).rows(4).turn shouldBe Some(0.0)
    // edits stored before the Turn column still decode
    LeaderboardEdits.decode("lb1\nBasicStep\t1\t2\tc=Rock|e=1").get("BasicStep", LeaderboardRowKey(1, 2)) shouldBe
      Some(LeaderboardRowEdit(category = Some("Rock"), exception = Some(true)))
  }

  test("bars are numbered 1..N for multi-bar captures and DSL timelines") {
    def fp(beat: Int, foot: Foot) = Footprint(Dancer.Leader, foot, Vector(MotionFootprints.countOf(beat)), Vector(beat), Vec2(0, 0), 0.0,
      FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val t = LeaderboardTable.fromCaptured("Crossbody Lead", 32, Vector(fp(8, Foot.Left), fp(17, Foot.Right), fp(24, Foot.Left)), Vector.empty,
      activeBeat = Some(26))
    t.rows.map(_.bar).distinct shouldBe Vector(1, 2, 3, 4)
    t.barCount shouldBe 4
    t.rows(8).bar shouldBe 2; t.rows(8).count shouldBe 1; t.rows(8).foot shouldBe Some(Foot.Left)
    t.rows(17).bar shouldBe 3; t.rows(17).count shouldBe 2; t.rows(17).foot shouldBe Some(Foot.Right)
    t.rows(24).bar shouldBe 4
    (t.activeBar, t.activeCount) shouldBe (4, 3)
    val base = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val two  = base.copy(frames = base.frames ++ base.frames.map(f => f.copy(beat = f.beat + 8)))
    val dt   = LeaderboardTable.fromTimeline(two, activeBeat = Some(12))
    dt.rows.map(_.bar) shouldBe (Vector.fill(8)(1) ++ Vector.fill(8)(2))
    (dt.activeBar, dt.activeCount) shouldBe (2, 5)
  }

  test("bar navigation: previous / next clamp to the bars; range-relative beats map to absolute beats") {
    LeaderboardNav.step(1, -1, 4) shouldBe 1
    LeaderboardNav.step(1, +1, 4) shouldBe 2
    LeaderboardNav.step(4, +1, 4) shouldBe 4
    LeaderboardNav.step(3, -1, 4) shouldBe 2
    LeaderboardNav.canStep(1, -1, 4) shouldBe false
    LeaderboardNav.canStep(1, +1, 1) shouldBe false
    LeaderboardNav.absoluteBeat(0, 1, 4) shouldBe 0
    LeaderboardNav.absoluteBeat(3, 3, 4) shouldBe 19
    LeaderboardNav.absoluteBeat(17, 3, 4) shouldBe 17 // wraps inside range 3-4 (16 counts)
  }


  test("Direction column: defaults on BasicStep, Left/Right on side moves, edit, persistence and reset") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val t0 = LeaderboardTable.fromTimeline(tl)
    t0.rows.map(_.direction) shouldBe Vector(
      Some(LeaderboardDirection.Forward),  // 1: L +1
      None,                                // 2: R rock
      Some(LeaderboardDirection.Backward), // 3: L -1
      None,                                // 4: pause
      Some(LeaderboardDirection.Backward), // 5: R -1
      None,                                // 6: L rock
      Some(LeaderboardDirection.Forward),  // 7: R +1
      None                                 // 8: pause
    )
    LeaderboardDirection.defaultFor(Some(Step(Foot.Left, Move.Side))) shouldBe Some(LeaderboardDirection.Left)
    LeaderboardDirection.defaultFor(Some(Step(Foot.Right, Move.Side))) shouldBe Some(LeaderboardDirection.Right)

    val ed = LeaderboardEdits.Empty
      .set("BasicStep", LeaderboardRowKey(1, 2), LeaderboardRowEdit(direction = Some(Some(LeaderboardDirection.Left))))
      .set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(direction = Some(None)))
    val rt = LeaderboardEdits.decode(LeaderboardEdits.encode(ed))
    rt shouldBe ed
    val t1 = LeaderboardTable.fromTimeline(tl, rt)
    t1.rows(1).direction shouldBe Some(LeaderboardDirection.Left)
    t1.rows(1).directionLabel shouldBe "Left"
    t1.rows(0).direction shouldBe None
    // backwards-compatible with edits saved before Direction existed
    LeaderboardEdits.decode("lb1\nBasicStep\t1\t5\tc=Turn|t=-90.0").get("BasicStep", LeaderboardRowKey(1, 5)) shouldBe
      Some(LeaderboardRowEdit(category = Some("Turn"), turn = Some(Some(-90.0)), direction = None))
    // reset restores default direction
    LeaderboardTable.fromTimeline(tl, rt.resetFigure("BasicStep")).rows(0).direction shouldBe Some(LeaderboardDirection.Forward)
  }

  test("LeaderboardViewport: 2-bar scrollable window, auto-follow active bar, scrollbar stepping") {
    LeaderboardViewport.VisibleBars shouldBe 2
    val w1 = LeaderboardViewport.window(totalBars0 = 4, topBar0 = 1)
    (w1.startBar, w1.endBar, w1.scrollable) shouldBe ((1, 2, true))
    w1.thumbTop shouldBe (0.0 +- 1e-9)
    w1.thumbHeight shouldBe (0.5 +- 1e-9)

    val top2 = LeaderboardViewport.step(1, +1, 4)
    top2 shouldBe 2
    val w2 = LeaderboardViewport.window(4, top2)
    (w2.startBar, w2.endBar) shouldBe ((2, 3))
    LeaderboardViewport.step(top2, +1, 4) shouldBe 3
    LeaderboardViewport.step(3, +1, 4) shouldBe 3 // clamped at maxTopBar = 3 (Bars 3-4)
    LeaderboardViewport.canStep(3, +1, 4) shouldBe false
    LeaderboardViewport.canStep(3, -1, 4) shouldBe true

    // Auto-follow active bar on a 6-bar figure
    LeaderboardViewport.followActive(currentTopBar = 1, activeBar = 2, totalBars = 6) shouldBe 1
    LeaderboardViewport.followActive(currentTopBar = 1, activeBar = 3, totalBars = 6) shouldBe 2
    LeaderboardViewport.followActive(currentTopBar = 1, activeBar = 6, totalBars = 6) shouldBe 5
    LeaderboardViewport.followActive(currentTopBar = 4, activeBar = 1, totalBars = 6) shouldBe 1

    // Single-bar and 2-bar figures are not scrollable
    LeaderboardViewport.window(1, 1).scrollable shouldBe false
    LeaderboardViewport.window(2, 1).scrollable shouldBe false
  }

  test("LeaderboardEditorPlacement: Centered in Leaderboard camera, SideRight in all other presets") {
    LeaderboardEditorPlacement.of(CameraPreset.Leaderboard) shouldBe LeaderboardEditorPlacement.Centered
    for p <- CameraPreset.Choices.filterNot(_ == CameraPreset.Leaderboard) do
      LeaderboardEditorPlacement.of(p) shouldBe LeaderboardEditorPlacement.SideRight
  }

  test("45-degree Triptych: Leaderboard (+45 deg left wing) and Followerboard (-45 deg right wing) align flush with Video Wall and mirror across x = 0") {
    val vw = VideoWallLayout.Default
    val lb = LeaderboardLayout.Default
    val fb = LeaderboardLayout.FollowerDefault

    // Angles & inward-facing normals
    lb.yaw shouldBe (math.Pi / 4 +- 1e-9)
    fb.yaw shouldBe (-math.Pi / 4 +- 1e-9)
    val s2 = math.sqrt(2.0) / 2.0
    lb.normal.x shouldBe (s2 +- 1e-9)
    lb.normal.z shouldBe (s2 +- 1e-9)
    fb.normal.x shouldBe (-s2 +- 1e-9)
    fb.normal.z shouldBe (s2 +- 1e-9)

    // Vertical alignment with Video Wall
    lb.center.y shouldBe (vw.center.y +- 1e-9)
    fb.center.y shouldBe (vw.center.y +- 1e-9)

    // Flush inner edges with clean seam gap, angling forward into the studio (z > vw.center.z)
    val vwLeftX  = vw.center.x - vw.width / 2
    val vwRightX = vw.center.x + vw.width / 2
    lb.rightEdge.x shouldBe (vwLeftX - LeaderboardLayout.WingGap +- 1e-9)
    lb.rightEdge.z shouldBe (vw.center.z +- 1e-9)
    lb.leftEdge.z should be > vw.center.z
    fb.leftEdge.x shouldBe (vwRightX + LeaderboardLayout.WingGap +- 1e-9)
    fb.leftEdge.z shouldBe (vw.center.z +- 1e-9)
    fb.rightEdge.z should be > vw.center.z

    // Exact mirror symmetry across x = 0
    fb.center.x shouldBe (-lb.center.x +- 1e-9)
    fb.center.y shouldBe (lb.center.y +- 1e-9)
    fb.center.z shouldBe (lb.center.z +- 1e-9)
    fb.leftEdge.x shouldBe (-lb.rightEdge.x +- 1e-9)
    fb.rightEdge.x shouldBe (-lb.leftEdge.x +- 1e-9)
  }

  test("Followerboard: builds Follower-only DSL and captured tables with Follower FootstepRule, separate storage key, edits, and placement") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val ft = LeaderboardTable.fromTimeline(tl, dancer = Dancer.Follower)
    ft.dancer shouldBe Dancer.Follower
    ft.rows.map(_.footLabel) shouldBe Vector("R", "L", "R", "—", "L", "R", "L", "—")
    ft.rows.map(_.expectedFootLabel) shouldBe Vector("R", "L", "R", "—", "L", "R", "L", "—")
    ft.rows.foreach(_.ruleStatus shouldBe LeaderboardRuleStatus.Valid)
    // Follower BasicStep directions mirror Leader: count 1 Backward, count 3 Forward, count 5 Forward, count 7 Backward
    ft.rows(0).direction shouldBe Some(LeaderboardDirection.Backward)
    ft.rows(2).direction shouldBe Some(LeaderboardDirection.Forward)
    ft.rows(4).direction shouldBe Some(LeaderboardDirection.Forward)
    ft.rows(6).direction shouldBe Some(LeaderboardDirection.Backward)

    // Captured Follower steps ignore Leader steps and evaluate against Dancer.Follower
    val fPrint = Footprint(Dancer.Follower, Foot.Right, Vector(1), Vector(0), Vec2(0, 0), 0.0, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val lPrint = Footprint(Dancer.Leader, Foot.Right, Vector(2), Vector(1), Vec2(0, 0), 0.0, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val fCap = LeaderboardTable.fromCaptured("Crossbody Lead", 16, Vector(fPrint, lPrint), Vector.empty, dancer = Dancer.Follower)
    fCap.dancer shouldBe Dancer.Follower
    fCap.barCount shouldBe 2
    fCap.rows(0).foot shouldBe Some(Foot.Right)
    fCap.rows(0).ruleStatus shouldBe LeaderboardRuleStatus.Valid
    fCap.rows(1).foot shouldBe None

    // Separate persistence key & independent exception predicate for Follower
    LeaderboardEdits.storageKey(Dancer.Leader) shouldBe LeaderboardEdits.StorageKey
    LeaderboardEdits.storageKey(Dancer.Follower) shouldBe LeaderboardEdits.FollowerStorageKey
    LeaderboardEdits.FollowerStorageKey should not be LeaderboardEdits.StorageKey

    val fEdits = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(foot = Some(Some(Foot.Left)), exception = Some(true), turn = Some(Some(90.0))))
    val fTableEdited = LeaderboardTable.fromTimeline(tl, fEdits, dancer = Dancer.Follower)
    fTableEdited.rows(0).ruleStatus shouldBe LeaderboardRuleStatus.Exception
    fTableEdited.rows(0).turn shouldBe Some(90.0)
    val excPred = fEdits.exceptionPredicate("BasicStep", FootstepReview.NoExceptions, Dancer.Follower)
    excPred(Dancer.Follower, 1) shouldBe true
    excPred(Dancer.Leader, 1) shouldBe false

    // Placement: Followerboard is Centered only in Followerboard camera, SideRight everywhere else
    LeaderboardEditorPlacement.of(CameraPreset.Followerboard, Dancer.Follower) shouldBe LeaderboardEditorPlacement.Centered
    LeaderboardEditorPlacement.of(CameraPreset.Leaderboard, Dancer.Follower) shouldBe LeaderboardEditorPlacement.SideRight
    LeaderboardEditorPlacement.of(CameraPreset.Front, Dancer.Follower) shouldBe LeaderboardEditorPlacement.SideRight
    LeaderboardEditorPlacement.of(CameraPreset.Leaderboard, Dancer.Leader) shouldBe LeaderboardEditorPlacement.Centered
    LeaderboardEditorPlacement.of(CameraPreset.Followerboard, Dancer.Leader) shouldBe LeaderboardEditorPlacement.SideRight
  }

  test("arrow-key stepping wraps at the whole loop: from Bar 2 Count 5 / Bar 3 Count 2 it steps on, not back to bar 1") {
    import Transport.BeatStep.*
    // 4-bar capture range (32 counts): Bar 2 Count 5 = beat 12
    Transport.stepBeat(12.0, NextBeat, 32) shouldBe 13.0
    Transport.stepBeat(12.0, PreviousBeat, 32) shouldBe 11.0
    Transport.stepBeat(17.0, NextBeat, 32) shouldBe 18.0 // Bar 3 Count 2 -> Count 3
    Transport.stepBeat(31.0, NextBeat, 32) shouldBe 0.0  // wraps at the end of the range
    Transport.stepBeat(0.0, PreviousBeat, 32) shouldBe 31.0
    Transport().stepFrom(12.0, NextBeat, 32).beat shouldBe 13.0
    // the old 8-count default is unchanged for one-bar figures
    Transport.stepBeat(7.0, NextBeat) shouldBe 0.0
    Transport.stepBeat(4.0, NextBeat) shouldBe 5.0
  }

  test("bar Move names: Crossbody Lead defaults, BasicStep default, edit, persistence (backwards-compatible) and reset") {
    def fp(beat: Int, foot: Foot) = Footprint(Dancer.Leader, foot, Vector(MotionFootprints.countOf(beat)), Vector(beat), Vec2(0, 0), 0.0,
      FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val cb = LeaderboardTable.fromCaptured("Crossbody Lead", 32, Vector(fp(0, Foot.Left)), Vector.empty)
    (1 to 4).map(cb.moveOf) shouldBe Vector("Basic Step", "Crossbody Lead", "Basic Step", "Crossbody Lead")
    cb.hasEdits shouldBe false
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    LeaderboardTable.fromTimeline(tl).moveOf(1) shouldBe "Basic Step"
    LeaderboardBarMove.defaultFor("Guapea", 1) shouldBe "Guapea"
    LeaderboardBarMove.Suggestions should contain allOf ("Basic Step", "Crossbody Lead", "Cucaracha", "Guapea", "Right Turn", "Left Turn")

    val e = LeaderboardEdits.Empty.setMove("Crossbody Lead", 3, Some("Right Turn"))
      .set("Crossbody Lead", LeaderboardRowKey(1, 1), LeaderboardRowEdit(note = Some("x")))
    val d = LeaderboardEdits.decode(LeaderboardEdits.encode(e))
    d shouldBe e
    val t = LeaderboardTable.fromCaptured("Crossbody Lead", 32, Vector(fp(0, Foot.Left)), Vector.empty, edits = d)
    t.moveOf(3) shouldBe "Right Turn"
    t.moveOf(2) shouldBe "Crossbody Lead"
    t.hasEdits shouldBe true
    d.hasEdits("Crossbody Lead") shouldBe true
    val r = d.resetFigure("Crossbody Lead")
    r.barMoves shouldBe empty
    LeaderboardTable.fromCaptured("Crossbody Lead", 32, Vector.empty, Vector.empty, edits = r).moveOf(3) shouldBe "Basic Step"
    // old saved edits (no bar lines) still decode
    LeaderboardEdits.decode("lb1\nBasicStep\t1\t2\tc=Rock").barMoves shouldBe empty
  }

  test("Turn on the standing foot: category Turn with a foot and degrees is valid on any count and persists") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val e = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 4),
      LeaderboardRowEdit(category = Some("Turn"), foot = Some(Some(Foot.Left)), turn = Some(Some(45.0))))
    val t = LeaderboardTable.fromTimeline(tl, LeaderboardEdits.decode(LeaderboardEdits.encode(e)))
    t.rows(3).category shouldBe "Turn"
    t.rows(3).foot shouldBe Some(Foot.Left)
    t.rows(3).turn shouldBe Some(45.0)
    t.rows(3).ruleStatus shouldBe LeaderboardRuleStatus.Valid
    LeaderboardTable.statusOf(4, Some(Foot.Left), false) shouldBe LeaderboardRuleStatus.FlaggedPauseCount
  }

  test("captured steps: automatic Direction and Turn from consecutive prints of the same foot") {
    def fp(beat: Int, foot: Foot, x: Double, z: Double, yawDeg: Double, dancer: Dancer = Dancer.Leader, dancerYaw: Double = 0.0) =
      Footprint(dancer, foot, Vector(MotionFootprints.countOf(beat)), Vector(beat), Vec2(x, z), math.toRadians(yawDeg),
        FootContact.Whole, FootprintStatus.Completed, Vector.empty, dancerYaw = dancerYaw)
    // dancer faces +z (yaw 0): forward +z, right -x
    CapturedStepAnalysis.directionOf(Vec2(0, 0.3), 0.0) shouldBe Some(LeaderboardDirection.Forward)
    CapturedStepAnalysis.directionOf(Vec2(0, -0.3), 0.0) shouldBe Some(LeaderboardDirection.Backward)
    CapturedStepAnalysis.directionOf(Vec2(-0.3, 0.02), 0.0) shouldBe Some(LeaderboardDirection.Right)
    CapturedStepAnalysis.directionOf(Vec2(0.3, 0.02), 0.0) shouldBe Some(LeaderboardDirection.Left)
    CapturedStepAnalysis.directionOf(Vec2(0.03, 0.04), 0.0) shouldBe None
    CapturedStepAnalysis.turnOf(0.0, math.toRadians(5.0)) shouldBe 0.0
    CapturedStepAnalysis.turnOf(0.0, math.toRadians(-6.9)) shouldBe 0.0
    CapturedStepAnalysis.turnOf(0.0, math.toRadians(46.5)) shouldBe 45.0
    CapturedStepAnalysis.turnOf(math.toRadians(170.0), math.toRadians(-170.0)) shouldBe 20.0 // wraps across 180
    CapturedStepAnalysis.turnOf(0.0, math.toRadians(-31.0)) shouldBe -30.0

    val prints = Vector(
      fp(0, Foot.Left, 0, 0, 0), fp(1, Foot.Right, 0.2, 0, 0),
      fp(2, Foot.Left, 0, 0.35, 2),      // forward, noise turn
      fp(4, Foot.Right, 0.2, -0.3, 0),   // backward
      fp(6, Foot.Left, 0.02, 0.36, 46.5) // pivot on the spot: no direction, +45
    )
    val t = LeaderboardTable.fromCaptured("Crossbody Lead", 8, prints, Vector.empty)
    t.rows(2).direction shouldBe Some(LeaderboardDirection.Forward)
    t.rows(2).turn shouldBe Some(0.0)
    t.rows(4).direction shouldBe Some(LeaderboardDirection.Backward)
    t.rows(6).direction shouldBe None
    t.rows(6).turn shouldBe Some(45.0)
    // Follower gets its own analysis
    val ft = LeaderboardTable.fromCaptured("Crossbody Lead", 8,
      Vector(fp(0, Foot.Right, 0, 0, 0, Dancer.Follower), fp(2, Foot.Right, 0, -0.3, -90, Dancer.Follower)), Vector.empty, dancer = Dancer.Follower)
    ft.rows(2).direction shouldBe Some(LeaderboardDirection.Backward)
    ft.rows(2).turn shouldBe Some(-90.0)
    // user edits override, Reset restores the analysis
    val e = LeaderboardEdits.Empty.set("Crossbody Lead", LeaderboardRowKey(1, 7),
      LeaderboardRowEdit(turn = Some(Some(90.0)), direction = Some(Some(LeaderboardDirection.Left))))
    val te = LeaderboardTable.fromCaptured("Crossbody Lead", 8, prints, Vector.empty, edits = e)
    te.rows(6).turn shouldBe Some(90.0)
    te.rows(6).direction shouldBe Some(LeaderboardDirection.Left)
    LeaderboardTable.fromCaptured("Crossbody Lead", 8, prints, Vector.empty, edits = e.resetFigure("Crossbody Lead")).rows(6).turn shouldBe Some(45.0)
  }

  test("Followerboard categorization follows the Follower's mirrored rules on BasicStep and on a captured bar") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val ft = LeaderboardTable.fromTimeline(tl, dancer = Dancer.Follower)
    ft.rows.map(_.footLabel) shouldBe Vector("R", "L", "R", "\u2014", "L", "R", "L", "\u2014")
    ft.rows.map(_.category) shouldBe Vector("Step", "Rock", "Step", "Pause", "Step", "Rock", "Step", "Pause")
    ft.rows.foreach(_.ruleStatus shouldBe LeaderboardRuleStatus.Valid)
    // captured Follower basic facing -z (towards the leader at +z... yaw = pi): forward is -z
    val yaw = math.Pi
    def fp(beat: Int, foot: Foot, x: Double, z: Double) =
      Footprint(Dancer.Follower, foot, Vector(MotionFootprints.countOf(beat)), Vector(beat), Vec2(x, z), yaw,
        FootContact.Whole, FootprintStatus.Completed, Vector.empty, dancerYaw = yaw)
    val prints = Vector(
      fp(0, Foot.Right, -0.1, 0.0), fp(0, Foot.Left, 0.1, 0.0), // both feet on count 1: the rule's R wins
      fp(1, Foot.Left, 0.1, 0.02),                               // rock L in place
      fp(2, Foot.Right, -0.1, -0.3),                             // R forward (towards -z)
      fp(4, Foot.Left, 0.1, -0.3),                               // L forward
      fp(5, Foot.Right, -0.1, -0.28),                            // rock R
      fp(6, Foot.Left, 0.1, 0.0)                                 // L back
    )
    val t = LeaderboardTable.fromCaptured("Crossbody Lead", 8, prints, Vector.empty, dancer = Dancer.Follower)
    t.rows.map(_.footLabel) shouldBe Vector("R", "L", "R", "\u2014", "L", "R", "L", "\u2014")
    t.rows.map(_.category) shouldBe Vector("Step", "Rock", "Step", "Pause", "Step", "Rock", "Step", "Pause")
    t.rows.foreach(_.ruleStatus shouldBe LeaderboardRuleStatus.Valid)
    t.rows(2).direction shouldBe Some(LeaderboardDirection.Forward)
    t.rows(6).direction shouldBe Some(LeaderboardDirection.Backward)
    t.rows(1).direction shouldBe None
    // the Leader board reads the same counts with the Leader's rule (rock on R at count 2)
    CapturedStepAnalysis.categoryOf(Dancer.Leader, 2, Some(Foot.Right), None) shouldBe "Rock"
    CapturedStepAnalysis.categoryOf(Dancer.Follower, 2, Some(Foot.Right), None) shouldBe "Step"
    CapturedStepAnalysis.categoryOf(Dancer.Follower, 4, None, None) shouldBe "Pause"
    CapturedStepAnalysis.categoryOf(Dancer.Follower, 7, Some(Foot.Left), Some(CapturedStepAnalysis.Auto(None, 45.0, 0.02))) shouldBe "Turn"
  }

  test("Pivot column: supporting-foot auto-analysis, edit, encode/decode backward compatibility, and reset") {
    def fp(beat: Int, foot: Foot, dancer: Dancer = Dancer.Leader) =
      Footprint(dancer, foot, Vector(MotionFootprints.countOf(beat)), Vector(beat), Vec2(0, 0), 0.0,
        FootContact.Whole, FootprintStatus.Completed, Vector.empty)

    // Leader steps R on count 5 (beat 4) while supporting Left foot pivots +23 deg on the floor -> rounds to +25
    // Follower steps L on count 5 (beat 4) while supporting Right foot pivots -26 deg -> rounds to -25
    val leaderSoles: Map[(Foot, Int), SoleMark] = Map(
      (Foot.Left, 0)  -> SoleMark(Vec2(0, 0), 0.0),
      (Foot.Right, 0) -> SoleMark(Vec2(-0.2, 0), 0.0),
      (Foot.Left, 3)  -> SoleMark(Vec2(0, 0.2), math.toRadians(10.0)),
      (Foot.Left, 4)  -> SoleMark(Vec2(0.02, 0.21), math.toRadians(33.0)), // +23 deg -> +25
      (Foot.Right, 3) -> SoleMark(Vec2(-0.2, 0.1), 0.0),
      (Foot.Right, 4) -> SoleMark(Vec2(-0.2, 0.5), math.toRadians(15.0))
    )
    val lPrints = Vector(fp(0, Foot.Left), fp(4, Foot.Right))
    val lt = LeaderboardTable.fromCaptured("Crossbody Lead", 8, lPrints, Vector.empty,
      dancer = Dancer.Leader, soleAt = (f, k) => leaderSoles.get((f, k)))
    lt.rows(0).pivot shouldBe Some(0.0)
    lt.rows(4).pivot shouldBe Some(25.0)
    lt.rows(4).pivotLabel shouldBe "25°"

    val followerSoles: Map[(Foot, Int), SoleMark] = Map(
      (Foot.Left, 3)  -> SoleMark(Vec2(0, 0.2), 0.0),
      (Foot.Left, 4)  -> SoleMark(Vec2(0, 0.6), 0.0),
      (Foot.Right, 3) -> SoleMark(Vec2(-0.2, 0.1), math.toRadians(20.0)),
      (Foot.Right, 4) -> SoleMark(Vec2(-0.19, 0.12), math.toRadians(-6.0)) // -26 deg -> -25
    )
    val fPrints = Vector(fp(4, Foot.Left, Dancer.Follower))
    val ft = LeaderboardTable.fromCaptured("Crossbody Lead", 8, fPrints, Vector.empty,
      dancer = Dancer.Follower, soleAt = (f, k) => followerSoles.get((f, k)))
    ft.rows(4).pivot shouldBe Some(-25.0)

    // Edit, persist, backward-compatible decode, and reset
    val edits = LeaderboardEdits.Empty.set("Crossbody Lead", LeaderboardRowKey(1, 5), LeaderboardRowEdit(pivot = Some(Some(-45.0))))
    val roundTripped = LeaderboardEdits.decode(LeaderboardEdits.encode(edits))
    roundTripped shouldBe edits
    val ltEdited = LeaderboardTable.fromCaptured("Crossbody Lead", 8, lPrints, Vector.empty,
      edits = roundTripped, dancer = Dancer.Leader, soleAt = (f, k) => leaderSoles.get((f, k)))
    ltEdited.rows(4).pivot shouldBe Some(-45.0)
    ltEdited.hasEdits shouldBe true

    // Legacy encoded edits without p= still decode cleanly with pivot = None
    val legacy = LeaderboardEdits.decode("lb1\nBasicStep\t1\t1\tc=Step|t=90.0|d=F")
    legacy.get("BasicStep", LeaderboardRowKey(1, 1)).get.pivot shouldBe None
    legacy.get("BasicStep", LeaderboardRowKey(1, 1)).get.turn shouldBe Some(Some(90.0))
  }

  test("PivotArc.activeArcs builds floor arc arrows around the weighted supporting foot when Pivot != 0") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    // BasicStep default has pivot = 0 -> no arcs
    val t0 = LeaderboardTable.fromTimeline(tl, activeBeat = Some(0), dancer = Dancer.Leader)
    val fpL = Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(0.1, 0.2), 0.3, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val fpR = Footprint(Dancer.Leader, Foot.Right, Vector(2), Vector(1), Vec2(-0.1, 0.0), 0.5, FootContact.Whole, FootprintStatus.Completed, Vector.empty, stance = true)
    PivotArc.activeArcs(Seq(t0), Vector(fpL, fpR)) shouldBe empty

    // When Leader count 1 (stepping L) has Pivot = +45, arc sits on supporting foot R
    val edits = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(pivot = Some(Some(45.0))))
    val t1 = LeaderboardTable.fromTimeline(tl, edits, activeBeat = Some(0), dancer = Dancer.Leader)
    val arcs = PivotArc.activeArcs(Seq(t1), Vector(fpL, fpR))
    arcs.size shouldBe 1
    arcs.head.dancer shouldBe Dancer.Leader
    arcs.head.foot shouldBe Foot.Right
    (arcs.head.center - fpR.ballCenter).length should be < 1e-9
    arcs.head.pivotDeg shouldBe 45.0
    arcs.head.label shouldBe "+45°"
    arcs.head.radius shouldBe PivotArc.radiusFor(Dancer.Leader)
  }

  test("PivotArc stays stationary while progress advances monotonically and footprint rotates around ball of foot") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val edits = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(pivot = Some(Some(90.0))))
    val t1 = LeaderboardTable.fromTimeline(tl, edits, activeBeat = Some(0), dancer = Dancer.Leader)
    val fpL = Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(0.1, 0.2), 0.3, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val fpR = Footprint(Dancer.Leader, Foot.Right, Vector(2), Vector(1), Vec2(-0.1, 0.0), 0.5, FootContact.Whole, FootprintStatus.Completed, Vector.empty, stance = true)
    val basePrints = Vector(fpL, fpR)
    val expectedBall = fpR.ballCenter

    val progresses = Seq(0.0, 0.25, 0.5, 0.75, 1.0)
    val snapshots = progresses.map { p =>
      val arcs = PivotArc.activeArcs(Seq(t1), basePrints, progress = p)
      arcs.size shouldBe 1
      val rotated = PivotArc.applyToFootprints(basePrints, arcs)
      (arcs.head, rotated)
    }

    // Stationary arc: world position, orientation, sweep, and radius are invariant across the count
    val firstArc = snapshots.head._1
    snapshots.foreach { (arc, _) =>
      (arc.center - firstArc.center).length should be < 1e-9
      arc.startYaw shouldBe firstArc.startYaw +- 1e-9
      arc.endYaw shouldBe firstArc.endYaw +- 1e-9
      arc.radius shouldBe firstArc.radius +- 1e-9
      arc.pivotDeg shouldBe 90.0
    }

    // Progress indicator advances monotonically from startYaw to endYaw
    val yaws = snapshots.map(_._1.currentYaw)
    yaws.zip(yaws.tail).foreach { (a, b) => b should be > a }
    yaws.head shouldBe firstArc.startYaw +- 1e-9
    yaws.last shouldBe firstArc.endYaw +- 1e-9

    // Supporting footprint rotates around the ball of the foot (ballCenter invariant, center orbits, yaw matches currentYaw)
    // Aerial stepping footprint (fpL) stays completely untouched
    snapshots.foreach { (arc, rotated) =>
      val outL = rotated.find(_.foot == Foot.Left).get
      val outR = rotated.find(_.foot == Foot.Right).get
      outL shouldBe fpL
      (outR.ballCenter - expectedBall).length should be < 1e-9
      outR.yaw shouldBe arc.currentYaw +- 1e-9
    }
    // At progress = 1.0 (90 deg rotation), the footprint center itself moved while ballCenter stayed fixed
    val endR = snapshots.last._2.find(_.foot == Foot.Right).get
    (endR.center - fpR.center).length should be > 0.04
    (endR.ballCenter - expectedBall).length should be < 1e-9

    // Negative (clockwise) pivot also advances monotonically downward and clamps progress to [0, 1]
    val cwArc0 = PivotArc(Dancer.Follower, Foot.Left, Vec2(0, 0), 1.0, -180.0, PivotArc.radiusFor(Dancer.Follower), progress = -0.5)
    val cwArc1 = cwArc0.copy(progress = 0.5)
    val cwArc2 = cwArc0.copy(progress = 1.5)
    cwArc0.clampedProgress shouldBe 0.0
    cwArc2.clampedProgress shouldBe 1.0
    cwArc0.currentYaw shouldBe 1.0 +- 1e-9
    cwArc1.currentYaw shouldBe (1.0 - math.Pi / 2) +- 1e-9
    cwArc2.currentYaw shouldBe (1.0 - math.Pi) +- 1e-9
  }

  test("No PivotArc is drawn for non-pivot aerial Steps even when Turn != 0") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    // Step count 1 has Turn = +90 deg (aerial stepping foot turns) but Pivot = 0 / None -> must produce NO arc
    val turnOnlyEdits = LeaderboardEdits.Empty
      .set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(turn = Some(Some(90.0)), pivot = Some(Some(0.0))))
      .set("BasicStep", LeaderboardRowKey(1, 2), LeaderboardRowEdit(turn = Some(Some(-180.0)), pivot = Some(None)))
    val fpL = Footprint(Dancer.Leader, Foot.Left, Vector(1), Vector(0), Vec2(0.1, 0.2), 0.3, FootContact.Whole, FootprintStatus.Completed, Vector.empty)
    val fpR = Footprint(Dancer.Leader, Foot.Right, Vector(2), Vector(1), Vec2(-0.1, 0.0), 0.5, FootContact.Whole, FootprintStatus.Completed, Vector.empty, stance = true)

    val tBeat0 = LeaderboardTable.fromTimeline(tl, turnOnlyEdits, activeBeat = Some(0), dancer = Dancer.Leader)
    tBeat0.rows(0).turn shouldBe Some(90.0)
    PivotArc.activeArcs(Seq(tBeat0), Vector(fpL, fpR), progress = 0.5) shouldBe empty

    val tBeat1 = LeaderboardTable.fromTimeline(tl, turnOnlyEdits, activeBeat = Some(1), dancer = Dancer.Leader)
    tBeat1.rows(1).turn shouldBe Some(-180.0)
    PivotArc.activeArcs(Seq(tBeat1), Vector(fpL, fpR), progress = 0.5) shouldBe empty
  }

  test("default per-bar Move names for Spot Turn and She Goes, He Goes, She Goes") {
    (1 to 3).map(b => LeaderboardBarMove.defaultFor("Spot Turn", b)) shouldBe
      Vector("Basic Step", "Spot Turn", "Basic Step")
    (1 to 4).map(b => LeaderboardBarMove.defaultFor("She Goes, He Goes, She Goes", b)) shouldBe
      Vector("Basic Step", "She Goes", "He Goes, She Goes", "Basic Step")
    LeaderboardBarMove.Suggestions should contain allOf ("Spot Turn", "She Goes", "He Goes, She Goes")
  }

  test("default per-bar Move names for Behind-the-Back Hand Change, Spot Turn and Inside Turn") {
    (1 to 4).map(b => LeaderboardBarMove.defaultFor("Behind-the-Back Hand Change, Spot Turn", b)) shouldBe
      Vector("Basic Step", "Behind-the-Back Hand Change", "Spot Turn", "Basic Step")
    (1 to 4).map(b => LeaderboardBarMove.defaultFor("Inside Turn", b)) shouldBe
      Vector("Basic Step", "Inside Turn", "Basic Step", "Inside Turn")
    LeaderboardBarMove.Suggestions should contain allOf ("Behind-the-Back Hand Change", "Inside Turn")
  }

  test("Handhold column shows value only when the handhold changes and supports all 7 HandHoldChoice options") {
    val preds = Map(
      (1, 1) -> StepPrediction("TestFig", Dancer.Leader, 1, 1, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.LeftLeft), Some(HandPlane.SolarPlexus)),
      (1, 2) -> StepPrediction("TestFig", Dancer.Leader, 1, 2, "Rock", Some(Foot.Right), None, 0.99, None, Some(HandHold.LeftLeft), Some(HandPlane.Chest)),
      (1, 3) -> StepPrediction("TestFig", Dancer.Leader, 1, 3, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.RightRight), Some(HandPlane.Halo)),
      (1, 4) -> StepPrediction("TestFig", Dancer.Leader, 1, 4, "Pause", None, None, 1.0, None, Some(HandHold.RightRight), Some(HandPlane.Hip))
    )
    val t = LeaderboardTable.fromCaptured("TestFig", 8, Vector.empty, Vector.empty, mlPredictions = preds)
    t.rows(0).handHoldChanged shouldBe true
    t.rows(0).handHoldDisplayLabel shouldBe HandHoldChoice.label(HandHold.LeftLeft)
    t.rows(1).handHoldChanged shouldBe false
    t.rows(1).handHoldDisplayLabel shouldBe ""
    t.rows(2).handHoldChanged shouldBe true
    t.rows(2).handHoldDisplayLabel shouldBe HandHoldChoice.label(HandHold.RightRight)
    t.rows(3).handHoldChanged shouldBe false
    t.rows(3).handHoldDisplayLabel shouldBe ""
    t.rows(0).handLevel shouldBe Some(HandPlane.SolarPlexus)
    t.rows(2).handLevel shouldBe Some(HandPlane.Halo)
    t.rows(2).handLevelLabel shouldBe "Halo"
    HandHoldChoice.Options should have size 7
    LeaderboardHandLevel.Choices should have size 7
    LeaderboardHandLevel.parse("Bellybutton") shouldBe Some(HandPlane.SolarPlexus)
    LeaderboardHandLevel.parse("Shoulder or Neck") shouldBe Some(HandPlane.NeckShoulder)
  }

  test("Handhold and Level edits persist through LeaderboardEdits encode/decode and reset cleanly") {
    val key = LeaderboardRowKey(1, 3)
    val edits = LeaderboardEdits.Empty.set(
      "BasicStep",
      key,
      LeaderboardRowEdit(handHold = Some(Some(HandHold.CrossHandsRightUp)), handLevel = Some(Some(HandPlane.Halo)))
    )
    val decoded = LeaderboardEdits.decode(LeaderboardEdits.encode(edits))
    decoded.get("BasicStep", key).flatMap(_.handHold) shouldBe Some(Some(HandHold.CrossHandsRightUp))
    decoded.get("BasicStep", key).flatMap(_.handLevel) shouldBe Some(Some(HandPlane.Halo))
    decoded.resetFigure("BasicStep").hasEdits("BasicStep") shouldBe false
  }
  private def predictionsBundle: StepClassifierBundle =
    val candidates = Vector(
      "web/public/mocap/step_classifier_predictions.json",
      "../web/public/mocap/step_classifier_predictions.json",
      "../../web/public/mocap/step_classifier_predictions.json"
    )
    val fs0 = scalajs.js.Dynamic.global.require("fs")
    val file = candidates.find(c => fs0.existsSync(c).asInstanceOf[Boolean]).getOrElse(fail("step_classifier_predictions.json not found"))
    val fs = scalajs.js.Dynamic.global.require("fs")
    StepClassifierBundle.parseJson(fs.readFileSync(file, "UTF-8").asInstanceOf[String])

  test("Level column shows a hand level only when it changes or first appears (same rule as Handhold)") {
    val preds = Map(
      (1, 1) -> StepPrediction("TestFig", Dancer.Leader, 1, 1, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.LeftRight), Some(HandPlane.Chest)),
      (1, 2) -> StepPrediction("TestFig", Dancer.Leader, 1, 2, "Rock", Some(Foot.Right), None, 0.99, None, Some(HandHold.LeftRight), Some(HandPlane.Chest)),
      (1, 3) -> StepPrediction("TestFig", Dancer.Leader, 1, 3, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.LeftRight), Some(HandPlane.Hip)),
      (1, 4) -> StepPrediction("TestFig", Dancer.Leader, 1, 4, "Pause", None, None, 1.0, None, Some(HandHold.LeftRight), Some(HandPlane.Hip)),
      (1, 5) -> StepPrediction("TestFig", Dancer.Leader, 1, 5, "Step", Some(Foot.Right), None, 0.99, None, Some(HandHold.LeftRight), Some(HandPlane.Chest))
    )
    val t = LeaderboardTable.fromCaptured("TestFig", 8, Vector.empty, Vector.empty, mlPredictions = preds)
    t.rows.take(5).map(_.handLevelChanged) shouldBe Vector(true, false, true, false, true)
    t.rows.take(5).map(_.handLevelDisplayLabel) shouldBe Vector("Chest", "", LeaderboardHandLevel.label(HandPlane.Hip), "", "Chest")
    t.rows.take(5).map(_.handLevelDisplayShortLabel.nonEmpty) shouldBe Vector(true, false, true, false, true)
    // the underlying level stays available on unchanged rows
    t.rows(1).handLevel shouldBe Some(HandPlane.Chest)
  }

  test("Bar header includes the handhold at the start of this bar") {
    val preds = Map(
      (1, 1) -> StepPrediction("TestFig", Dancer.Leader, 1, 1, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.BothHands), Some(HandPlane.Chest)),
      (1, 4) -> StepPrediction("TestFig", Dancer.Leader, 1, 4, "Pause", None, None, 1.0, None, Some(HandHold.RightRight), Some(HandPlane.Chest)),
      (2, 2) -> StepPrediction("TestFig", Dancer.Leader, 2, 2, "Rock", Some(Foot.Right), None, 0.99, None, Some(HandHold.LeftRight), Some(HandPlane.Chest))
    )
    val t = LeaderboardTable.fromCaptured("TestFig", 16, Vector.empty, Vector.empty, mlPredictions = preds)
    t.barStartHandHold(1) shouldBe Some(HandHold.BothHands)
    // bar 2 starts without a hold of its own: the hold in effect (RightRight since bar 1 count 4) is carried over
    t.barStartHandHold(2) shouldBe Some(HandHold.RightRight)
    t.barHeaderLabel(1) shouldBe t.moveOf(1) + " \u00b7 " + HandHoldChoice.label(HandHold.BothHands)
    t.barHeaderLabel(2) shouldBe t.moveOf(2) + " \u00b7 " + HandHoldChoice.label(HandHold.RightRight)
    val none = LeaderboardTable.fromCaptured("TestFig", 8, Vector.empty, Vector.empty)
    none.barHeaderLabel(1) shouldBe none.moveOf(1)
  }

  test("BasicStep timeline (Closed, no DSL handholds) takes Handhold and Level from the video hand analysis") {
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val plain = LeaderboardTable.fromTimeline(tl, activeBeat = Some(0))
    plain.rows.flatMap(_.handHold) shouldBe empty
    val bundle = predictionsBundle
    for dancer <- Seq(Dancer.Leader, Dancer.Follower) do
      val analyzed = bundle.forFigure(tl.figureName, dancer)
      analyzed should not be empty
      val t = LeaderboardTable.withAnalyzedHands(LeaderboardTable.fromTimeline(tl, dancer = dancer), analyzed)
      t.rows.flatMap(_.handHold) should not be empty
      t.rows.flatMap(_.handLevel) should not be empty
      t.rows.head.handHold shouldBe Some(HandHold.LeftRight)
      t.rows.head.handHoldChanged shouldBe true
      t.rows.head.handLevelChanged shouldBe true
      t.rows.head.handHoldDisplayLabel shouldBe HandHoldChoice.label(HandHold.LeftRight)
      t.barStartHandHold(1) shouldBe Some(HandHold.LeftRight)
      t.barHeaderLabel(1) should endWith(HandHoldChoice.label(HandHold.LeftRight))
      // change-only: after the first LeftRight no further handhold is shown for BasicStep
      t.rows.tail.count(_.handHoldDisplayLabel.nonEmpty) shouldBe 0
      // level is shown exactly on rows where it differs from the previous shown level
      var prev: Option[HandPlane] = None
      for r <- t.rows do
        val expect = r.handLevel.exists(l => !prev.contains(l))
        r.handLevelChanged shouldBe expect
        r.handLevel.foreach(l => prev = Some(l))
    // analyzed values never override existing row values
    val edited = LeaderboardEdits.Empty.set("BasicStep", LeaderboardRowKey(1, 1), LeaderboardRowEdit(handHold = Some(Some(HandHold.LeftLeft))))
    val e = LeaderboardTable.withAnalyzedHands(LeaderboardTable.fromTimeline(tl, edits = edited), bundle.forFigure("BasicStep", Dancer.Leader))
    e.rows.head.handHold shouldBe Some(HandHold.LeftLeft)
  }

  test("all 6 existing Salsa Studio takes provide Handhold and Level for Leader and Follower") {
    val bundle = predictionsBundle
    val tl = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    for take <- CaptureTake.values do
      for dancer <- Seq(Dancer.Leader, Dancer.Follower) do
        val analyzed = bundle.forFigure(take.label, dancer)
        withClue(s"${take.label} / ${dancer}: ") {
          analyzed should not be empty
          val t =
            if take == CaptureTake.BasicStep then
              LeaderboardTable.withAnalyzedHands(LeaderboardTable.fromTimeline(tl, dancer = dancer), analyzed)
            else
              val counts = analyzed.keys.map((b, c) => (b - 1) * 8 + c).max
              LeaderboardTable.fromCaptured(take.label, counts, Vector.empty, Vector.empty, dancer = dancer, mlPredictions = analyzed)
          t.rows.exists(_.handLevel.isDefined) shouldBe true
          t.rows.exists(_.handLevelDisplayLabel.nonEmpty) shouldBe true
          t.rows.count(_.handLevelDisplayLabel.nonEmpty) shouldBe t.rows.count(_.handLevelChanged)
          if take != CaptureTake.SpotTurn then t.rows.exists(_.handHold.isDefined) shouldBe true
          t.bars.foreach(b => t.barStartHandHolds.contains(b) shouldBe true)
        }
  }

  test("Bar header shows the starting Position, then the Handhold, of this bar") {
    val bundle = predictionsBundle
    val sep = " \u00b7 "
    // timeline boards: the position comes from the DSL timeline frames
    val closed = Timeline.compile(BasicStep.figure(Position.Closed), Timing.On1).toOption.get
    val bt = LeaderboardTable.withAnalyzedHands(LeaderboardTable.fromTimeline(closed), bundle.forFigure("BasicStep", Dancer.Leader))
    bt.bars.foreach(b => bt.barStartPosition(b) shouldBe Some(Position.Closed))
    bt.barStartStateLabel(1) shouldBe "Closed, " + HandHoldChoice.label(HandHold.LeftRight)
    bt.barHeaderLabel(1) shouldBe bt.moveOf(1) + sep + "Closed, Left–Right"
    val open = Timeline.compile(BasicStep.figure(Position.Open), Timing.On1).toOption.get
    val ot = LeaderboardTable.fromTimeline(open)
    ot.barStartPosition(1) shouldBe Some(Position.Open)
    // Open position BasicStep holds both hands in the DSL, so the handhold follows the position
    ot.barStartHandHoldLabel(1) shouldBe HandHoldChoice.label(HandHold.BothHands)
    ot.barStartStateLabel(1) shouldBe "Open, " + ot.barStartHandHoldLabel(1)

    // captured boards: Crossbody Lead is Half Open in every bar, She Goes, He Goes, She Goes starts in Open position
    val expected = Map(
      CaptureTake.BasicStep.label                  -> "Closed",
      CaptureTake.CrossbodyLead.label              -> "HalfOpen",
      CaptureTake.SpotTurn.label                   -> "Open",
      CaptureTake.SheGoes.label                    -> "Open",
      CaptureTake.BehindTheBackSpotTurn.label      -> "Open",
      CaptureTake.InsideTurn.label                 -> "Open"
    )
    for take <- CaptureTake.values if take != CaptureTake.BasicStep do
      for dancer <- Seq(Dancer.Leader, Dancer.Follower) do
        val analyzed = bundle.forFigure(take.label, dancer)
        val counts = analyzed.keys.map((b, c) => (b - 1) * 8 + c).max
        val t = LeaderboardTable.fromCaptured(take.label, counts, Vector.empty, Vector.empty, dancer = dancer, mlPredictions = analyzed)
        withClue(s"${take.label} / ${dancer}: ") {
          t.bars.foreach(b => t.barStartPositionLabel(b) shouldBe expected(take.label))
          val parts = Vector(t.barStartPositionLabel(1), t.barStartHandHoldLabel(1)).filter(_.nonEmpty)
          t.barStartStateLabel(1) shouldBe parts.mkString(", ")
          t.barStartStateLabel(1) should startWith(expected(take.label))
          t.barHeaderLabel(1) shouldBe t.moveOf(1) + sep + t.barStartStateLabel(1)
        }
    val cb = bundle.forFigure(CaptureTake.CrossbodyLead.label, Dancer.Leader)
    val cbt = LeaderboardTable.fromCaptured(CaptureTake.CrossbodyLead.label, 32, Vector.empty, Vector.empty, mlPredictions = cb)
    cbt.barStartStateLabel(1) shouldBe "HalfOpen, Both Hands"
    cbt.bars.size should be > 1
    cbt.bars.foreach(b => cbt.barStartPosition(b) shouldBe Some(Position.HalfOpen))
    val sg = bundle.forFigure(CaptureTake.SheGoes.label, Dancer.Leader)
    val sgt = LeaderboardTable.fromCaptured(CaptureTake.SheGoes.label, 24, Vector.empty, Vector.empty, mlPredictions = sg)
    sgt.barStartStateLabel(1) shouldBe "Open, Both Hands"

    // missing fields: no dangling comma, and nothing extra when neither is known
    val onlyHold = LeaderboardTable.fromCaptured("TestFig", 8, Vector.empty, Vector.empty, mlPredictions = Map(
      (1, 1) -> StepPrediction("TestFig", Dancer.Leader, 1, 1, "Step", Some(Foot.Left), None, 0.99, None, Some(HandHold.RightRight), None)
    ))
    onlyHold.barStartPosition(1) shouldBe None
    onlyHold.barStartStateLabel(1) shouldBe "Right–Right"
    onlyHold.barHeaderLabel(1) shouldBe onlyHold.moveOf(1) + sep + "Right–Right"
    val nothing = LeaderboardTable.fromCaptured("TestFig", 8, Vector.empty, Vector.empty)
    nothing.barStartStateLabel(1) shouldBe ""
    nothing.barHeaderLabel(1) shouldBe nothing.moveOf(1)
    val onlyPos = cbt.copy(barStartHandHolds = Map.empty)
    onlyPos.barStartStateLabel(1) shouldBe "HalfOpen"
    onlyPos.barHeaderLabel(1) shouldBe onlyPos.moveOf(1) + sep + "HalfOpen"
  }


