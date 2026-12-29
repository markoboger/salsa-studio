package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The camera presets of the "Ansicht" dropdown (CameraPreset) and the mannequins hidden in the top view. */
class CameraPresetSpec extends AnyFunSuite with Matchers:
  private val closed = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(Position.Closed))).poseAt(0.0)
  private val L = closed.leader.placement
  private val F = closed.follower.placement
  private def pose(p: CameraPreset) = CameraPreset.pose(p, L, F).get
  private def flat(v: Vec3) = Vec2(v.x, v.z)
  private def near(a: Vec2, b: Vec2, eps: Double = 1e-9) = (a - b).length shouldBe 0.0 +- eps

  test("the radio buttons in one row: Standard, Top, Side, Leader, Follower; the free state selects none") {
    CameraPreset.Radios.map(_.label) shouldBe Vector("Standard", "Top", "Side", "Leader", "Follower", "Video", "Leaderboard", "Followerboard")
    CameraPreset.Radios shouldBe Vector(CameraPreset.Front, CameraPreset.Top, CameraPreset.Side, CameraPreset.BehindLeader, CameraPreset.BehindFollower, CameraPreset.Video, CameraPreset.Leaderboard, CameraPreset.Followerboard)
    CameraPreset.selected(CameraPreset.Free) shouldBe None
    CameraPreset.Radios.foreach(p => CameraPreset.selected(p) shouldBe Some(p))
  }

  test("the presets in order; Free has no pose; values round trip") {
    CameraPreset.Choices shouldBe Vector(CameraPreset.Free, CameraPreset.Front, CameraPreset.Top, CameraPreset.Side, CameraPreset.BehindLeader, CameraPreset.BehindFollower, CameraPreset.Video, CameraPreset.Leaderboard, CameraPreset.Followerboard)
    CameraPreset.Choices.map(_.label) shouldBe Vector("Free", "Standard", "Top", "Side", "Leader", "Follower", "Video", "Leaderboard", "Followerboard")
    CameraPreset.pose(CameraPreset.Free, L, F) shouldBe None
    CameraPreset.Choices.foreach(p => CameraPreset.parse(p.toString) shouldBe Some(p))
    CameraPreset.parse("nope") shouldBe None
  }

  test("top view: straight down onto the couple's centre; it counts as the top view, the others do not") {
    val c   = (L.anchor + F.anchor) * 0.5
    val top = pose(CameraPreset.Top)
    near(flat(top.target), c)
    top.target.y shouldBe 0.0
    top.position.y shouldBe CameraPreset.TopHeight
    near(flat(top.position), c, 0.01)
    CameraPreset.looksStraightDown(top.position, top.target) shouldBe true
    for p <- Seq(CameraPreset.Front, CameraPreset.Side, CameraPreset.BehindLeader, CameraPreset.BehindFollower) do
      CameraPreset.looksStraightDown(pose(p).position, pose(p).target) shouldBe false
    CameraPreset.looksStraightDown(Vec3(0, 3, 0.1), Vec3(0, 0, 0)) shouldBe true  // 1.9 degrees
    CameraPreset.looksStraightDown(Vec3(0, 3, 0.5), Vec3(0, 0, 0)) shouldBe false // 9.5 degrees
    CameraPreset.looksStraightDown(Vec3(0, 0, 0), Vec3(0, 3, 0)) shouldBe false   // looking up
  }

  test("top view hides both mannequins; leaving it restores the visible-dancers filter unchanged") {
    for v <- DancerVisibility.values; d <- Dancer.values do
      CameraPreset.showsMannequin(v, d, topDown = true) shouldBe false
      CameraPreset.showsMannequin(v, d, topDown = false) shouldBe v.shows(d)
  }

  test("side view: from the side of the couple's axis (towards +z), level with the couple, looking at its centre") {
    val (c, u, n) = CameraPreset.frame(L, F)
    val s = pose(CameraPreset.Side)
    near(flat(s.target), c)
    val off = flat(s.position) - c
    off.length shouldBe CameraPreset.SideDistance +- 1e-9
    math.abs(off.x * u.x + off.z * u.z) shouldBe 0.0 +- 1e-9 // perpendicular to the leader-follower axis
    s.position.z should be > c.z
    s.position.y shouldBe CameraPreset.SideHeight
    n.length shouldBe 1.0 +- 1e-9
  }

  test("Leader and Follower: behind the dancer, same distance and height, rotated further behind, looking at the couple") {
    val radius = math.hypot(CameraPreset.RearCameraX, CameraPreset.RearCameraZ)
    radius shouldBe math.hypot(0.30, 3.90) +- 0.01
    for aspect <- Seq(16.0 / 9.0, 1440.0 / 900.0, 4.0 / 3.0) do
      for (preset, leaderSide) <- Seq((CameraPreset.BehindLeader, true), (CameraPreset.BehindFollower, false)) do
        val p   = CameraPreset.pose(preset, L, F, aspect).get
        val cam = flat(p.position)
        cam.x shouldBe (if leaderSide then CameraPreset.RearCameraX else -CameraPreset.RearCameraX) +- 1e-9
        cam.z shouldBe CameraPreset.RearCameraZ +- 1e-9
        p.position.y shouldBe CameraPreset.RearCameraHeight
        CameraPreset.RearCameraHeight should (be >= 1.1 and be <= 1.2)
        // rotated further behind than the previous position (Leader x = -0.30, Follower x = +0.30)
        if leaderSide then cam.x should be < -0.30 else cam.x should be > 0.30
        // looks at the couple
        p.target shouldBe Vec3(0, CameraPreset.RearLookHeight, 0)
        // independent of where the couple stands
        CameraPreset.pose(preset, L.copy(anchor = L.anchor + Vec2(1, 1)), F, aspect).get shouldBe p
      // mirror symmetry
      val pl = CameraPreset.pose(CameraPreset.BehindLeader, L, F, aspect).get
      val pf = CameraPreset.pose(CameraPreset.BehindFollower, L, F, aspect).get
      pl.position.x shouldBe -pf.position.x +- 1e-9
      pl.position.z shouldBe pf.position.z +- 1e-9
  }

  test("the presets frame the couple wherever it is: a moved couple moves every preset by the same offset") {
    val d  = Vec2(1.2, -0.7)
    val L2 = L.copy(anchor = L.anchor + d); val F2 = F.copy(anchor = F.anchor + d)
    for p <- CameraPreset.Choices.filterNot(p => p == CameraPreset.Free || p == CameraPreset.Video || p == CameraPreset.Leaderboard || p == CameraPreset.Followerboard ||
        p == CameraPreset.BehindLeader || p == CameraPreset.BehindFollower) do
      val a = CameraPreset.pose(p, L, F).get; val b = CameraPreset.pose(p, L2, F2).get
      near(flat(b.position) - flat(a.position), d)
      near(flat(b.target) - flat(a.target), d)
      b.position.y shouldBe a.position.y
  }

  test("a couple on one spot (no axis): the leader's facing is the axis") {
    val (_, u, _) = CameraPreset.frame(L, L)
    near(u, Vec2(0, 1).rotated(L.yaw))
  }

  test("Video view: straight in front of the video wall, looking at its centre, far enough that the whole video fits") {
    val wall = VideoWallLayout.Default
    for aspect <- Seq(16.0 / 9.0, 4.0 / 3.0, 0.6, 2.4) do
      val cp = CameraPreset.videoPose(wall, 45.0, aspect)
      cp.target shouldBe wall.center
      val d = cp.position - wall.center
      // in front of the wall along its normal
      d.x shouldBe 0.0 +- 1e-9
      d.y shouldBe 0.0 +- 1e-9
      d.z should be > 0.0
      val dist  = d.length
      val vHalf = math.toRadians(45.0) / 2
      val hHalf = math.atan(math.tan(vHalf) * aspect)
      (wall.height / 2) / (dist * math.tan(vHalf)) should be <= 1.0
      (wall.width / 2) / (dist * math.tan(hHalf)) should be <= 1.0
      // and it fills the screen: one of the two directions uses at least 90 % of the view
      math.max((wall.height / 2) / (dist * math.tan(vHalf)), (wall.width / 2) / (dist * math.tan(hHalf))) should be >= 0.9
    CameraPreset.pose(CameraPreset.Video, L, F) shouldBe None
  }

  test("Followerboard camera preset frames the -45 deg right wing straight-on along its normal") {
    val board = LeaderboardLayout.FollowerDefault
    val p     = CameraPreset.leaderboardPose(board, fovDegrees = 45.0, aspect = 16.0 / 9.0)
    p.target shouldBe board.center
    val diff = p.position - board.center
    val dist = diff.length
    dist should be > 1.0
    (diff * (1.0 / dist)).x shouldBe (board.normal.x +- 1e-9)
    (diff * (1.0 / dist)).y shouldBe (0.0 +- 1e-9)
    (diff * (1.0 / dist)).z shouldBe (board.normal.z +- 1e-9)
    CameraPreset.parse("Followerboard") shouldBe Some(CameraPreset.Followerboard)
    CameraPreset.pose(CameraPreset.Followerboard, L, F) shouldBe None
  }
