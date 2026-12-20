package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class DancerAlignmentSpec extends AnyFunSuite with Matchers:

  test("DancerShift translates points, sole marks, and footprints uniformly") {
    val s  = DancerShift(0.25, -0.15)
    val p  = s.applyTo(Vec2(1.0, 2.0))
    p.x shouldBe (1.25 +- 1e-9)
    p.z shouldBe (1.85 +- 1e-9)

    val sm = s.applyTo(SoleMark(Vec2(-0.5, 0.4), yaw = 0.7, soleY = 0.01))
    sm.center.x shouldBe (-0.25 +- 1e-9)
    sm.center.z shouldBe (0.25 +- 1e-9)
    sm.yaw shouldBe (0.7 +- 1e-9)
    sm.soleY shouldBe (0.01 +- 1e-9)
  }

  test("DancerShift localOffsetForStage negates X when stage is mirrored") {
    val s = DancerShift(0.30, -0.12)
    s.localOffsetForStage(mirrored = false) shouldBe Vec2(0.30, -0.12)
    s.localOffsetForStage(mirrored = true) shouldBe Vec2(-0.30, -0.12)
  }

  test("AlignDirection nudges follow dancer facing yaw in Salsa Studio convention") {
    val f0 = DancerShift.Zero.nudge(AlignDirection.Forward, 0.0, 0.05)
    f0.dx shouldBe (0.0 +- 1e-9)
    f0.dz shouldBe (0.05 +- 1e-9)

    val b0 = DancerShift.Zero.nudge(AlignDirection.Backward, 0.0, 0.05)
    b0.dx shouldBe (0.0 +- 1e-9)
    b0.dz shouldBe (-0.05 +- 1e-9)

    val l0 = DancerShift.Zero.nudge(AlignDirection.Left, 0.0, 0.05)
    l0.dx shouldBe (0.05 +- 1e-9)
    l0.dz shouldBe (0.0 +- 1e-9)

    val r0 = DancerShift.Zero.nudge(AlignDirection.Right, 0.0, 0.05)
    r0.dx shouldBe (-0.05 +- 1e-9)
    r0.dz shouldBe (0.0 +- 1e-9)

    val f90 = DancerShift.Zero.nudge(AlignDirection.Forward, math.Pi / 2, 0.10)
    f90.dx shouldBe (0.10 +- 1e-9)
    f90.dz shouldBe (0.0 +- 1e-9)

    val l90 = DancerShift.Zero.nudge(AlignDirection.Left, math.Pi / 2, 0.10)
    l90.dx shouldBe (0.0 +- 1e-9)
    l90.dz shouldBe (-0.10 +- 1e-9)
  }

  test("CaptureAlignment shifts Leader and Follower independently across all bars and composes with individual footprint edits") {
    val align = CaptureAlignment(leader = DancerShift(0.20, -0.10), follower = DancerShift(-0.15, 0.30))
    val baseSoles = Map(
      (Dancer.Leader, Foot.Left)    -> SoleMark(Vec2(0.0, 0.0), 0.0),
      (Dancer.Leader, Foot.Right)   -> SoleMark(Vec2(-0.2, 0.1), 0.0),
      (Dancer.Follower, Foot.Left)  -> SoleMark(Vec2(0.0, 0.6), math.Pi),
      (Dancer.Follower, Foot.Right) -> SoleMark(Vec2(0.2, 0.5), math.Pi)
    )
    val shifted = align.applyTo(baseSoles)
    shifted((Dancer.Leader, Foot.Left)).center.x shouldBe (0.20 +- 1e-9)
    shifted((Dancer.Leader, Foot.Left)).center.z shouldBe (-0.10 +- 1e-9)
    shifted((Dancer.Follower, Foot.Left)).center.x shouldBe (-0.15 +- 1e-9)
    shifted((Dancer.Follower, Foot.Left)).center.z shouldBe (0.90 +- 1e-9)

    // Individual footprint edit on bar 2 (cycleBeat = 8) composes cleanly on top of dancer alignment
    val key = FootprintKey("Spot Turn", Timing.On1, Dancer.Leader, 8)
    val edits = FootprintEdits.Empty.moveBy(Seq(key), Vec2(0.04, 0.06), dancerYaw = 0.0)
    val rawPrint = Footprint(
      dancer = Dancer.Leader, foot = Foot.Left,
      counts = Vector(1), beats = Vector(8),
      center = shifted((Dancer.Leader, Foot.Left)).center,
      yaw = 0.0, contact = FootContact.Whole,
      status = FootprintStatus.Planned,
      keys = Vector(key), edited = false, dancerYaw = 0.0,
      strength = 1.0, stance = false, next = true, previous = false
    )
    val placed = edits.placed(rawPrint)
    placed.center.x shouldBe (0.24 +- 1e-9)
    placed.center.z shouldBe (-0.04 +- 1e-9)

    // Shifting Leader further preserves individual per-step offset
    val align2 = align.update(Dancer.Leader)(_.translate(0.10, 0.05))
    val shifted2 = align2.applyTo(baseSoles)
    val placed2 = edits.placed(rawPrint.copy(center = shifted2((Dancer.Leader, Foot.Left)).center))
    placed2.center.x shouldBe (0.34 +- 1e-9)
    placed2.center.z shouldBe (0.01 +- 1e-9)

    // Resetting Leader restores Leader while keeping Follower shift intact
    val afterResetLeader = align.reset(Dancer.Leader)
    afterResetLeader.leader.isZero shouldBe true
    afterResetLeader.follower shouldBe DancerShift(-0.15, 0.30)
  }

  test("DancerAlignmentCodec round-trips structured JSON, rejects wrong format/version, and drops zero entries") {
    val a = DancerAlignments.Empty
      .update("Spot Turn", Dancer.Leader)(_.translate(0.18, -0.07))
      .update("Spot Turn", Dancer.Follower)(_.translate(-0.12, 0.22))
      .update("Crossbody Lead", Dancer.Follower)(_.translate(0.05, 0.0))
      .update("Zero Figure", Dancer.Leader)(identity)

    val json = DancerAlignmentCodec.encode(a)
    json should include (DancerAlignmentCodec.Format)
    json should not include "Zero Figure"

    val decoded = DancerAlignmentCodec.decode(json)
    decoded shouldBe Right(a)
    decoded.toOption.get.forFigure("Spot Turn").leader shouldBe DancerShift(0.18, -0.07)
    decoded.toOption.get.forFigure("Spot Turn").follower shouldBe DancerShift(-0.12, 0.22)
    decoded.toOption.get.forFigure("Crossbody Lead").leader shouldBe DancerShift.Zero
    decoded.toOption.get.forFigure("Crossbody Lead").follower shouldBe DancerShift(0.05, 0.0)

    val cleared = a.resetFigure("Spot Turn")
    cleared.forFigure("Spot Turn").isZero shouldBe true
    DancerAlignmentCodec.encode(cleared) should not include "Spot Turn"

    DancerAlignmentCodec.decode("""{"format":"wrong","version":1}""").isLeft shouldBe true
    DancerAlignmentCodec.decode("""{"format":"salsa-studio/capture-dancer-alignment","version":99}""").isLeft shouldBe true
  }

  test("DancerAlignGizmo picks all 4 arrows and ring accurately for both Leader and Follower") {
    val leaderPose   = DancerAlignGizmo.DancerGizmoPose(Dancer.Leader, Vec2(0.0, 0.0), yaw = 0.0)
    val followerPose = DancerAlignGizmo.DancerGizmoPose(Dancer.Follower, Vec2(0.0, 1.5), yaw = math.Pi)
    val poses        = Seq(leaderPose, followerPose)

    for dir <- AlignDirection.values do
      DancerAlignGizmo.pick(poses, DancerAlignGizmo.arrowCenter(leaderPose, dir)) shouldBe
        Some(DancerAlignGizmo.GizmoHit.Arrow(Dancer.Leader, dir))
      DancerAlignGizmo.pick(poses, DancerAlignGizmo.arrowCenter(followerPose, dir)) shouldBe
        Some(DancerAlignGizmo.GizmoHit.Arrow(Dancer.Follower, dir))

    DancerAlignGizmo.pick(poses, DancerAlignGizmo.ringPoint(leaderPose)) shouldBe
      Some(DancerAlignGizmo.GizmoHit.Ring(Dancer.Leader))
    DancerAlignGizmo.pick(poses, DancerAlignGizmo.ringPoint(followerPose)) shouldBe
      Some(DancerAlignGizmo.GizmoHit.Ring(Dancer.Follower))

    // Center inside the ring (where individual footprints live) is NOT captured by the gizmo
    DancerAlignGizmo.pick(poses, Vec2(0.0, 0.0)) shouldBe None
    DancerAlignGizmo.pick(poses, Vec2(0.0, 1.5)) shouldBe None

    // Axis-constrained drag projection along Forward arrow ignores perpendicular drift
    val proj = DancerAlignGizmo.projectAlongArrow(AlignDirection.Forward, 0.0, Vec2(0.30, 0.12))
    proj.x shouldBe (0.0 +- 1e-9)
    proj.z shouldBe (0.12 +- 1e-9)
  }


  test("AlignGizmoToggle defaults to OFF, resets to OFF on Edit-mode change, and never changes the applied offsets") {
    AlignGizmoToggle().on shouldBe false
    AlignGizmoToggle.DefaultOn shouldBe false
    val on = AlignGizmoToggle().toggled
    on.on shouldBe true
    on.toggled.on shouldBe false
    on.onEditModeChange.on shouldBe false
    AlignGizmoToggle().gizmoActive(editMode = true, captureActive = true) shouldBe false
    on.gizmoActive(editMode = true, captureActive = true) shouldBe true
    on.gizmoActive(editMode = false, captureActive = true) shouldBe false
    on.gizmoActive(editMode = true, captureActive = false) shouldBe false
    val a = CaptureAlignment(DancerShift(0.1, -0.2), DancerShift(-0.05, 0.3))
    AlignGizmoToggle().appliedAlignment(a) shouldBe a
    on.appliedAlignment(a) shouldBe a
  }

  test("slimmer gizmo keeps arrows outside the ring and hit-testable") {
    DancerAlignGizmo.ArrowStartRadius should be > (DancerAlignGizmo.RingRadius + DancerAlignGizmo.RingHalfWidth)
    DancerAlignGizmo.ArrowTipRadius - DancerAlignGizmo.ArrowHeadLength should be > DancerAlignGizmo.ArrowStartRadius
    DancerAlignGizmo.RingHalfWidth should be < 0.02
  }

  test("DancerAlignSupport: captures and the video-driven BasicStep are supported, with separate storage keys") {
    DancerAlignSupport.supported(captureActive = true, videoDriven = false) shouldBe true
    DancerAlignSupport.supported(captureActive = false, videoDriven = true) shouldBe true
    DancerAlignSupport.supported(captureActive = false, videoDriven = false) shouldBe false
    DancerAlignSupport.storageKey("Spot Turn", captureActive = true, videoDriven = false) shouldBe Some("Spot Turn")
    DancerAlignSupport.storageKey("BasicStep", captureActive = false, videoDriven = true) shouldBe Some("BasicStep (video-driven)")
    DancerAlignSupport.storageKey("Guapea", captureActive = false, videoDriven = false) shouldBe None
    val all = DancerAlignments.Empty
      .update("BasicStep (video-driven)", Dancer.Leader)(_.translate(0.1, 0.0))
      .update("BasicStep", Dancer.Follower)(_.translate(0.0, 0.2))
    DancerAlignSupport.alignmentOf(all, "BasicStep", captureActive = false, videoDriven = true) shouldBe
      CaptureAlignment(DancerShift(0.1, 0.0), DancerShift.Zero)
    DancerAlignSupport.alignmentOf(all, "BasicStep", captureActive = true, videoDriven = false) shouldBe
      CaptureAlignment(DancerShift.Zero, DancerShift(0.0, 0.2))
    DancerAlignSupport.alignmentOf(all, "BasicStep", captureActive = false, videoDriven = false) shouldBe CaptureAlignment.Zero
    val back = DancerAlignmentCodec.decode(DancerAlignmentCodec.encode(all)).toOption.get
    back.forFigure("BasicStep (video-driven)").leader shouldBe DancerShift(0.1, 0.0)
  }

  test("Pivot arcs are floor marks: no overlay, depth-tested like the footprints") {
    PivotArcLayer.Overlay shouldBe false
    PivotArcLayer.depthTest shouldBe FootprintLayer.DepthTest
    FootprintLayer.DepthTest shouldBe true
  }
