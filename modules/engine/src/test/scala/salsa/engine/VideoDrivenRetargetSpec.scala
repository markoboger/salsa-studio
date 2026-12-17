package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, Foot, Position}

/** The GVHMR Basic Step capture as an editable 8-count cycle (VideoBasicStepCapture, VideoCaptureProfile) and its
  * video-driven retarget onto the SMPL-X Neutral skeletons (VideoDrivenRetarget, VideoBasicStep).
  */
class VideoDrivenRetargetSpec extends AnyFunSuite with Matchers:
  private val step     = VideoBasicStep.default
  private val dancers  = List(step.leader, step.follower)
  private val dense    = Vector.tabulate(8 * 32)(i => i / 32.0)
  private def horiz(v: Vec3) = Vec3(v.x, 0, v.z)
  private def iOf(d: VideoDancerSteps, n: String) = d.skeleton.index(n)
  private def ankleIndex(d: VideoDancerSteps, f: Foot) = iOf(d, if f == Foot.Left then "LeftFoot" else "RightFoot")
  private def toeIndex(d: VideoDancerSteps, f: Foot) = iOf(d, if f == Foot.Left then "LeftToeBase" else "RightToeBase")
  private def captureJoints(d: VideoDancerSteps, p: Double) = SmplxRetarget.joints(d.skeleton, d.profile.poseAt(d.skeleton, p))
  private def heading(v: Vec3) = math.atan2(v.x, v.z)
  private def angleDiff(a: Double, b: Double) = math.abs(math.atan2(math.sin(a - b), math.cos(a - b)))
  private def validPose(s: SmplxSkeleton, p: SmplxPose): Unit =
    p.local.size shouldBe 55
    p.local.size shouldBe s.size
    p.isFinite shouldBe true
    p.local.foreach(q => q.norm shouldBe 1.0 +- 1e-6)

  test("the generated capture covers 8 counts for both dancers on the 55-joint SMPL-X Neutral skeletons") {
    for d <- dancers do
      d.profile.samples.size shouldBe 64
      d.profile.samplesPerCount shouldBe 8
      d.profile.footPlacements.size shouldBe 16
      d.profile.framesUsed should be > 250
      d.skeleton.size shouldBe 55
      d.profile.samples.foreach { s =>
        s.body.size shouldBe VideoCaptureProfile.BodyJoints
        s.body.foreach(_.norm shouldBe 1.0 +- 1e-9)
        s.weightOnRight should (be >= 0.0 and be <= 1.0)
      }
    VideoBasicStepCapture.CountOneSeconds shouldBe 1.161 +- 1e-9
    VideoBasicStepCapture.SecondsPerCount shouldBe 0.3111 +- 1e-9
  }

  test("the dancers stand where the video has them: leader west facing east, follower east facing west") {
    val (l, f) = (step.leader.placement, step.follower.placement)
    l.anchor.x should be < f.anchor.x
    angleDiff(l.yaw, math.Pi / 2) should be < 0.25
    angleDiff(f.yaw, -math.Pi / 2) should be < 0.25
    (f.anchor - l.anchor).length should (be > 0.2 and be < 0.8)
  }

  test("the extracted foot placements are the captured ankles on the floor (position and yaw)") {
    for d <- dancers; p <- d.profile.footPlacements do
      val j     = captureJoints(d, p.phase)
      val ankle = j(ankleIndex(d, p.foot))
      val toe   = j(toeIndex(d, p.foot))
      ankle.x shouldBe p.x +- 0.003
      ankle.z shouldBe p.z +- 0.003
      angleDiff(heading(toe - ankle), p.yaw) should be < 0.03
      math.max(0.0, ankle.y - d.skeleton.ankleHeight) shouldBe p.heelLift +- 0.004
      p.phase should (be >= (p.count - 2).toDouble and be < p.count.toDouble)
  }

  test("the video's basic step: leader L forward on 1 and R back on 5, follower mirrored; held feet stay planted") {
    def z(d: VideoDancerSteps, c: Int, f: Foot) = d.profile.foot(c, f).z
    val (l, f) = (step.leader, step.follower)
    (z(l, 1, Foot.Left) - z(l, 3, Foot.Left)) should be > 0.3
    (z(l, 7, Foot.Right) - z(l, 5, Foot.Right)) should be > 0.3
    (z(f, 3, Foot.Right) - z(f, 1, Foot.Right)) should be > 0.3
    (z(f, 5, Foot.Left) - z(f, 7, Foot.Left)) should be > 0.3
    // the leader's R holds on 1-3, his L holds on 3-7
    for c <- 1 to 3 do l.profile.foot(c, Foot.Right).planted shouldBe true
    for c <- 3 to 7 do l.profile.foot(c, Foot.Left).planted shouldBe true
    l.stanceCounts(1, Foot.Left) shouldBe Vector(1, 2)
    l.stanceCounts(5, Foot.Right) shouldBe Vector(5, 6)
  }

  test("the cycle is seamless: count 8 runs into count 1 without a jump") {
    for d <- dancers do
      val roots = dense.map(p => d.profile.sampleAt(p).root)
      val steps = (roots :+ roots.head).sliding(2).map(w => w(0).distance(w(1))).toVector
      steps.last should be <= steps.init.max + 1e-9
      d.profile.sampleAt(8.0).root.distance(d.profile.sampleAt(0.0).root) shouldBe 0.0 +- 1e-12
      d.profile.sampleAt(-0.25).root.distance(d.profile.sampleAt(7.75).root) shouldBe 0.0 +- 1e-9
      for f <- Seq(Foot.Left, Foot.Right) do
        val a = dense.map(p => captureJoints(d, p)(ankleIndex(d, f)))
        val s = (a :+ a.head).sliding(2).map(w => w(0).distance(w(1))).toVector
        s.last should be <= s.init.max + 1e-9
  }

  test("planted soles sit on the floor (the root was lowered by the floor offset)") {
    for d <- dancers do
      val soles = dense.map { p =>
        val j = captureJoints(d, p)
        math.min(j(ankleIndex(d, Foot.Left)).y, j(ankleIndex(d, Foot.Right)).y) - d.skeleton.ankleHeight
      }.sorted
      soles(soles.size / 2) shouldBe 0.0 +- 0.005
      soles.head should be > -0.04
      d.profile.floorOffset should (be > -0.1 and be < 0.1)
  }

  test("unedited, the retarget is the captured video pose with natural hip, spine, arm and leg motion") {
    for d <- dancers do
      val frames = dense.map(d.frame(_))
      frames.foreach(fr => validPose(d.skeleton, fr.pose))
      frames.zip(dense).foreach { (fr, p) => fr.pose shouldBe d.profile.poseAt(d.skeleton, p) }
      // Cuban hip motion: the hips sway sideways and roll/turn over the cycle
      val xs = frames.map(_.pose.root.x)
      (xs.max - xs.min) should be > 0.02
      val pelvis = frames.map(_.pose.local(0))
      pelvis.map(q => (q * pelvis.head.conjugate).angle).max should be > math.toRadians(4)
      def range(joint: String) =
        val qs = frames.map(_.pose.local(iOf(d, joint)))
        qs.map(q => (q * qs.head.conjugate).angle).max
      for (j, min) <- Seq("Spine" -> 1.0, "Spine1" -> 1.0, "Spine2" -> 1.0, "Neck" -> 1.0, "LeftLeg" -> 5.0, "RightLeg" -> 5.0,
                          "LeftFoot" -> 3.0, "RightFoot" -> 3.0, "LeftUpLeg" -> 5.0, "RightUpLeg" -> 5.0) do
        withClue(d.dancer.toString + " " + j + ": ") { range(j) should be > math.toRadians(min) }
      // arms are not at the bind pose (T-pose): the upper arms hang
      for j <- Seq("LeftArm", "RightArm") do
        frames.map(_.pose.local(iOf(d, j)).angle).min should be > math.toRadians(20)
      // fingers keep the relaxed SMPL-X hand, the jaw and eyes the bind
      frames.head.pose.local.drop(SmplxSkeleton.FirstFinger) shouldBe d.skeleton.relaxedFingers
  }

  test("editing a foot in the DSL moves it onto the new spot while planted and keeps the video's upper body") {
    val leader = step.leader
    val edited = leader.moveFoot(1, Foot.Left, dx = 0.04, dz = 0.10)
    edited.stanceCounts(1, Foot.Left) shouldBe Vector(1, 2)
    edited.footAt(1, Foot.Left).z shouldBe leader.footAt(1, Foot.Left).z + 0.10 +- 1e-12
    edited.footAt(2, Foot.Left).z shouldBe leader.footAt(2, Foot.Left).z + 0.10 +- 1e-12
    edited.footAt(3, Foot.Left) shouldBe leader.footAt(3, Foot.Left)
    for c <- Seq(1, 2) do
      val pl = leader.profile.foot(c, Foot.Left)
      val fr = edited.frame(pl.phase)
      validPose(leader.skeleton, fr.pose)
      fr.leftAnkle.x shouldBe pl.x + 0.04 +- 0.004
      fr.leftAnkle.z shouldBe pl.z + 0.10 +- 0.004
      // the other foot stays exactly where the video has it
      fr.rightAnkle.distance(captureJoints(leader, pl.phase)(ankleIndex(leader, Foot.Right))) shouldBe 0.0 +- 0.002
    // the foot is back on the captured spot where it is unedited (counts 3..7)
    for c <- 3 to 7 do
      val pl = leader.profile.foot(c, Foot.Left)
      edited.frame(pl.phase).leftAnkle.distance(captureJoints(leader, pl.phase)(ankleIndex(leader, Foot.Left))) shouldBe 0.0 +- 0.002
    // everywhere: the upper body and the pelvis rotation are the video's, all 55 bones valid
    val upper = (VideoDrivenRetarget.UpperBodyJoints.map(leader.skeleton.index) + 0) ++ leader.skeleton.fingerIndices
    for p <- dense do
      val fr = edited.frame(p)
      val cap = leader.profile.poseAt(leader.skeleton, p)
      validPose(leader.skeleton, fr.pose)
      for i <- upper do fr.pose.local(i) shouldBe cap.local(i)
      // the hips follow the edit by at most the edit itself
      horiz(fr.pose.root - cap.root).length should be <= math.hypot(0.04, 0.10) + 1e-9
      // the feet reach their targets (the IK never runs out of leg here)
      fr.leftAnkle.distance(fr.leftTarget) shouldBe 0.0 +- 0.002
      fr.rightAnkle.distance(fr.rightTarget) shouldBe 0.0 +- 0.002
  }

  test("an edited foot travels smoothly: no jumps beyond the video's own speed plus the eased edit") {
    for (d, edit) <- Seq(step.leader -> step.leader.moveFoot(5, Foot.Right, dz = -0.12, dyaw = 0.3),
                         step.follower -> step.follower.moveFootCells(5, Foot.Left, forward = 0.5, left = -0.25)) do
      for f <- Seq(Foot.Left, Foot.Right) do
        val cap  = dense.map(p => captureJoints(d, p)(ankleIndex(d, f)))
        val ed   = dense.map(p => edit.frame(p).ankle(f))
        def jumps(a: Vector[Vec3]) = (a :+ a.head).sliding(2).map(w => w(0).distance(w(1))).toVector
        jumps(ed).max should be <= jumps(cap).max + 0.03
      // the hips move continuously, too
      val roots = dense.map(edit.frame(_).pose.root)
      (roots :+ roots.head).sliding(2).map(w => w(0).distance(w(1))).max should be < 0.06
  }

  test("a foot yaw edit turns the foot by that angle while it is planted") {
    val leader = step.leader
    val edited = leader.moveFoot(5, Foot.Right, dyaw = 0.3)
    val pl = leader.profile.foot(5, Foot.Right)
    val j  = SmplxRetarget.joints(leader.skeleton, edited.frame(pl.phase).pose)
    val c  = captureJoints(leader, pl.phase)
    val (ia, it) = (ankleIndex(leader, Foot.Right), toeIndex(leader, Foot.Right))
    angleDiff(heading(j(it) - j(ia)), heading(c(it) - c(ia)) + 0.3) should be < 0.01
    edited.footAt(5, Foot.Right).yaw shouldBe pl.yaw + 0.3 +- 1e-12
    edited.footAt(6, Foot.Right).yaw shouldBe leader.footAt(6, Foot.Right).yaw + 0.3 +- 1e-12
  }

  test("absolute DSL placements, per stance or per count, and edits that wrap across count 8 -> 1") {
    val s1 = VideoBasicStep.withLeaderFoot(1, Foot.Left, x = 0.10, z = 0.40, yaw = Some(0.2))
    for c <- Seq(1, 2) do
      val p = s1.leader.footAt(c, Foot.Left)
      if c == 1 then
        p.x shouldBe 0.10 +- 1e-12
        p.z shouldBe 0.40 +- 1e-12
        p.yaw shouldBe 0.2 +- 1e-12
      else
        // count 2 moves with its stance by the same offset
        p.z shouldBe step.leader.footAt(2, Foot.Left).z + (0.40 - step.leader.footAt(1, Foot.Left).z) +- 1e-12
    s1.leader.footAt(3, Foot.Left) shouldBe VideoBasicStep.leaderFootPlacements.find(p => p.count == 3 && p.foot == Foot.Left).get
    val s2 = step.leader.withFootAt(2, Foot.Left, x = 0.0, z = 0.6)
    s2.footAt(2, Foot.Left).z shouldBe 0.6 +- 1e-12
    s2.footAt(1, Foot.Left) shouldBe step.leader.footAt(1, Foot.Left)
    // the follower's R stands back from 8 through 2: one stance across the loop
    val st = step.follower.stanceCounts(1, Foot.Right)
    st should contain allOf (8, 1, 2)
    val wrapped = step.follower.moveFoot(1, Foot.Right, dz = -0.05)
    val keys = VideoDrivenRetarget.keys(wrapped.profile, Foot.Right, wrapped.right)
    VideoDrivenRetarget.offsetAt(keys, 7.999).dz shouldBe VideoDrivenRetarget.offsetAt(keys, 0.0).dz +- 1e-3
    VideoDrivenRetarget.offsetAt(keys, 0.5).dz shouldBe -0.05 +- 1e-12
    // several edits at once
    val multi = VideoBasicStep.withFootOverrides(
      (Dancer.Leader, 5, Foot.Right, FootOffset(dz = -0.05)), (Dancer.Follower, 1, Foot.Right, FootOffset(dz = -0.05)))
    multi.leader.footAt(5, Foot.Right).z shouldBe step.leader.footAt(5, Foot.Right).z - 0.05 +- 1e-12
    multi.follower.right shouldBe wrapped.right
  }

  test("hip offsets steer the body while the feet stay on their spots") {
    val off = Vec3(0.03, -0.03, -0.02)
    val s   = step.withHipOffset(Dancer.Follower, off)
    for p <- dense.grouped(8).map(_.head) do
      val fr  = s.follower.frame(p)
      val cap = step.follower.profile.poseAt(step.follower.skeleton, p)
      validPose(step.follower.skeleton, fr.pose)
      fr.pose.root.distance(cap.root + off) shouldBe 0.0 +- 1e-9
      fr.leftAnkle.distance(fr.leftTarget) shouldBe 0.0 +- 0.002
      fr.rightAnkle.distance(fr.rightTarget) shouldBe 0.0 +- 0.002
    step.follower.withHipOffset(off).edited shouldBe true
    step.follower.withHipOffset(off).resetEdits.edited shouldBe false
  }

  test("placements: the video's own or a DSL position's, ankles in Salsa Studio world coordinates") {
    val closed = step.inPosition(Position.Closed)
    closed.leader.placement shouldBe Position.Closed.placement(Dancer.Leader)
    closed.follower.placement shouldBe Position.Closed.placement(Dancer.Follower)
    val (l, f) = closed.frames(0.5)
    l.worldAnkle(Foot.Left).distance(Vec3.toWorld(l.placement, l.leftAnkle)) shouldBe 0.0 +- 1e-12
    l.pose shouldBe step.leader.frame(0.5).pose
    val pl = step.leader.footAt(1, Foot.Left)
    pl.world(step.leader.placement).x shouldBe Vec3.toWorld(step.leader.placement, Vec3(pl.x, 0, pl.z)).x +- 1e-12
    VideoBasicStep.positionAtVideoSeconds(1.161) shouldBe 0.0 +- 1e-12
    VideoBasicStep.positionAtVideoSeconds(1.161 + 8 * 0.3111) shouldBe 8.0 +- 1e-9
    f.pose.isFinite shouldBe true
  }

  test("the DSL's upper body (hand holds) can override the video's; hips and legs stay video-driven") {
    val player = PlayStart.player(salsa.dsl.BasicStep.figure(Position.Closed), salsa.dsl.Timing.On1, Position.Closed)
      .fold(e => fail(e.toString), identity)
    val dslPose = player.poseAt(0.5)
    val dsl = (SmplxRetarget.retarget(SmplxNeutral.Leader, dslPose.leader), SmplxRetarget.retarget(SmplxNeutral.Follower, dslPose.follower))
    val full = step.withUpperBodyDslOverride(1.0).frames(0.5, Some(dsl))
    val none = step.frames(0.5, Some(dsl))
    none._1.pose shouldBe step.leader.frame(0.5).pose
    val s = SmplxNeutral.Leader
    for n <- VideoDrivenRetarget.UpperBodyJoints do
      val i = s.index(n)
      (full._1.pose.local(i) * dsl._1.local(i).conjugate).angle shouldBe 0.0 +- 1e-6
    for n <- Seq("Hips", "LeftUpLeg", "RightLeg", "LeftFoot") do
      full._1.pose.local(s.index(n)) shouldBe none._1.pose.local(s.index(n))
    full._1.pose.root shouldBe none._1.pose.root
    validPose(s, full._1.pose)
    validPose(SmplxNeutral.Follower, full._2.pose)
  }
