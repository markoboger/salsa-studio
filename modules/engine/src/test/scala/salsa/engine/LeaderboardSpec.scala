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

  test("CameraPreset.leaderboardPose frames the whiteboard straight-on for desktop and mobile aspects") {
    val board = LeaderboardLayout.Default
    for aspect <- Seq(16.0 / 10.0, 16.0 / 9.0, 390.0 / 844.0) do
      val pose = CameraPreset.leaderboardPose(board, fovDegrees = 45.0, aspect = aspect)
      pose.target shouldBe board.center
      pose.position.x shouldBe (board.center.x +- 1e-9)
      pose.position.y shouldBe (board.center.y +- 1e-9)
      val dist = pose.position.z - board.center.z
      dist should be > 0.5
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
