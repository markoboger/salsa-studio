package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The hips carry the dance (Marko, 2026-12-12 18:09); the upper body stays still sideways, in rotation and in height and
  * only travels forward/back with the hips (18:14).
  */
class HipMotionSpec extends AnyFunSuite with Matchers:
  private val allPositions = Position.values.toList
  private val cell = Timeline.CellSize

  private def player(p: Position, timing: Timing = Timing.On1, heels: CoupleHeels = CoupleHeels.Flat) =
    PlayStart.player(BasicStep.figure(Position.Closed), timing, p, HandPlanes.Auto, heels).fold(e => fail(e.toString), identity)

  private def dancerPose(s: ScenePose, d: Dancer): DancerPose = if d == Dancer.Leader then s.leader else s.follower

  /** Every quarter beat from the lead-in through two 8-counts. */
  private val beats: List[Double] = (-4 to 64).map(_ / 4.0).toList

  /** Torso, shoulders, head and the contact anchors of a dancer, dancer-local. */
  private def upperBody(d: DancerPose): List[Vec3] =
    List(d.pelvis, BodyAnchors.shoulderLocal(d, Hand.Left), BodyAnchors.shoulderLocal(d, Hand.Right),
      d.pelvis + Vec3(0, Proportions.HeadCenterAbovePelvis, 0)) ++
      List(BodyPart.Back, BodyPart.Shoulder(Hand.Left), BodyPart.ShoulderBlade(Hand.Right), BodyPart.BehindHead).map(BodyAnchors.local(d, _))

  private def standingPelvis(p: Position, d: Dancer): Vec3 = StaticPose.of(p).dancer(d).pelvis

  /** The hip offset from the standing pelvis: what moves the hips (sideways, forward/back, dip). */
  private def fullHip(p: Position, d: Dancer, pose: DancerPose): Vec3 = pose.hips - standingPelvis(p, d)

  test("the constants: 3.5 cm sideways, hips follow half the weight foot's distance up to 6 cm, 8 degrees of rotation") {
    HipMotion.LateralShift shouldBe 0.035
    HipMotion.ForwardGain shouldBe 0.5
    HipMotion.ForwardMax shouldBe 0.06
    HipMotion.RotationDeg shouldBe 8.0
    HipMotion.MaxHorizontalOffset shouldBe 0.0695 +- 0.0001
    HipMotion.MaxHorizontalOffset should be < 0.10 // well within the 10-12 cm the torso could tolerate
    HipMotion.TorsoForwardShare shouldBe 4.0 / 3.0 +- 1e-12 // the shoulder line travels forward/back 4/3 of the hip's forward/back offset (8 cm; the belly 1.75, the head 1.4, see below)
    HipMotion.MaxHipsFromTorso shouldBe math.sqrt(0.035 * 0.035 + 0.02 * 0.02) +- 1e-12 // the hips are at most the 3.5 cm sideways and the 2 cm forward/back the 8 cm reference is ahead of the 6 cm hips
    HipMotion.torsoFollow(Vec3(0.035, -0.01, 0.06)).z shouldBe 0.08 +- 1e-12 // only forward/back (8 cm at 6 cm); not sideways, not the dip
    HipMotion.torsoFollow(Vec3(0.035, -0.01, 0.06)).x shouldBe 0.0
    HipMotion.torsoFollow(Vec3(0.035, -0.01, 0.06)).y shouldBe 0.0
  }

  test("the torso, shoulders, head and contact anchors stay still sideways and in height (within 1 mm) and follow the hips' forward/back offset exactly, on every beat, in every position, On1 and On2") {
    for p <- allPositions; timing <- List(Timing.On1, Timing.On2); d <- Dancer.values do
      val pl     = player(p, timing)
      val first  = dancerPose(pl.poseAt(-1.0), d)
      val firstP = upperBody(first)
      for b <- beats do
        val pose = dancerPose(pl.poseAt(b), d)
        val dz   = (pose.pelvis + pose.torsoOffset).z - first.pelvis.z // the drawn torso's forward/back travel: the hips' forward/back offset
        val refDz = pose.pelvis.z - first.pelvis.z // the hold reference (arms, contacts) travels rigidly by its own share
        val fwd  = fullHip(p, d, pose).z
        withClue(p.toString + " " + timing + " " + d + " beat " + b + ": ") {
          dz shouldBe HipMotion.TorsoForwardShare * fwd +- 1e-9 // exactly the torso reference's share of the hips' forward/back offset (0.4)
          math.abs(dz) should be <= HipMotion.MaxShoulderTravel + 1e-9
          for ((x, y), i) <- firstP.zip(upperBody(pose)).zipWithIndex do
            withClue("point " + i + ": ") {
              (y.x - x.x) shouldBe 0.0 +- 0.001 // still sideways
              (y.y - x.y) shouldBe 0.0 +- 0.001 // still in height
              (y.z - x.z) shouldBe refDz +- 0.001  // forward/back, rigidly (no rotation)
            }
        }
  }

  test("the torso does not turn or lean: the shoulder line and the pelvis-to-head axis keep their direction on every beat") {
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      val f  = dancerPose(pl.poseAt(-1.0), d)
      def axes(x: DancerPose) =
        (BodyAnchors.shoulderLocal(x, Hand.Left) - BodyAnchors.shoulderLocal(x, Hand.Right), BodyAnchors.shoulderLocal(x, Hand.Left) - x.pelvis)
      val (s0, u0) = axes(f)
      for b <- beats do
        val (s1, u1) = axes(dancerPose(pl.poseAt(b), d))
        withClue(p.toString + " " + d + " beat " + b) {
          (s1 - s0).length shouldBe 0.0 +- 1e-9
          (u1 - u0).length shouldBe 0.0 +- 1e-9
        }
  }

  test("no torso rotation or placement change: the placement (anchor and yaw) is the same on every beat") {
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      val p0 = dancerPose(pl.poseAt(-1.0), d).placement
      for b <- beats do
        val pb = dancerPose(pl.poseAt(b), d).placement
        withClue(p.toString + " " + d + " beat " + b) {
          pb.anchor.x shouldBe p0.anchor.x +- 1e-9
          pb.anchor.z shouldBe p0.anchor.z +- 1e-9
          pb.yaw shouldBe p0.yaw +- 1e-9
        }
  }

  test("the standing pose is unchanged: the beat -1 pose equals StaticPose.of, the hips are at the pelvis, no hip rotation") {
    for p <- allPositions; d <- Dancer.values do
      val st = StaticPose.of(p).dancer(d)
      val l  = dancerPose(player(p).poseAt(-1.0), d)
      withClue(p.toString + " " + d) {
        l shouldBe st
        st.hipShift shouldBe Vec3.Zero
        st.hipYaw shouldBe 0.0
        st.hips shouldBe st.pelvis
      }
  }

  test("a plain body (no still torso) is as before: the pelvis follows the weight foot, no hip offset") {
    val feet = StaticPose.footPose(Position.Open, Dancer.Leader).copy(left = Vec3(0.11, 0, 0.12), weightOnRight = 0.0)
    val plain = SimpleBodySolver().solve(feet)
    plain.pelvis.z should be > 0.05
    plain.hipShift shouldBe Vec3.Zero
    plain.hipYaw shouldBe 0.0
  }

  /** The hips on a count: which foot has the weight and where it stands decide the offset. */
  private def checkCounts(p: Position, d: Dancer): Unit =
    val pl = player(p)
    withClue(p.toString + " " + d + ": ") {
      for k <- 0 until 8 do
        val frame  = pl.timeline.frame(k).dancer(d)
        val pose   = dancerPose(pl.poseAt(k.toDouble), d)
        val st     = standingPelvis(p, d)
        val shift  = fullHip(p, d, pose) // the hips relative to the standing pelvis
        val support = frame.foot(frame.weight)
        withClue("count " + (k + 1) + ": ") {
          // direction: sideways towards the weight foot, with its full amplitude (the weight sits fully on one foot on the beat)
          val sign = if frame.weight == Foot.Left then 1.0 else -1.0
          shift.x shouldBe sign * HipMotion.LateralShift +- 1e-9
          // forward/back: towards the weight foot's side of the stance centre, half its distance, capped
          // (measured from the rest stance centre since 2026-12-15, so 1 and 5 are symmetric; the hold reference keeps the former centre)
          val c    = pl.restCentreZ(d)
          val want = math.max(-HipMotion.ForwardMax, math.min(HipMotion.ForwardMax, HipMotion.ForwardGain * (support.z - c)))
          val wantRef = math.max(-HipMotion.ForwardMax, math.min(HipMotion.ForwardMax, HipMotion.ForwardGain * support.z))
          shift.z shouldBe want +- 1e-9
          pose.hipOffset.z shouldBe want +- 1e-9
          if math.abs(support.z - c) > 1e-9 then math.signum(shift.z) shouldBe math.signum(support.z - c)
          // amplitude bounds
          math.abs(shift.x) should be <= HipMotion.LateralShift + 1e-9
          math.abs(shift.z) should be <= HipMotion.ForwardMax + 1e-9
          math.hypot(shift.x, shift.z) should be <= HipMotion.MaxHorizontalOffset + 1e-9
          // rotation: 8 degrees, the free hip goes forward (weight on L: positive yaw)
          pose.hipYaw shouldBe sign * HipMotion.RotationRad +- 1e-9
          math.abs(pose.hipYaw) should be <= math.toRadians(10.0)
          // the torso travels forward/back with the hips (exactly the forward/back offset) and stays put sideways and in height;
          // what is left between hips and torso is the sideways shift (and the dip)
          ((pose.pelvis + pose.torsoOffset).z - st.z) shouldBe HipMotion.TorsoForwardShare * want +- 1e-9 // the drawn torso
          (pose.pelvis.z - st.z) shouldBe HipMotion.TorsoForwardShare * wantRef +- 1e-9 // the hold reference: unchanged
          pose.pelvis.x shouldBe st.x +- 1e-12
          pose.pelvis.y shouldBe st.y +- 1e-12
          pose.hipShift.x shouldBe shift.x +- 1e-12
          pose.hipShift.z shouldBe (want - HipMotion.TorsoForwardShare * wantRef) +- 1e-12
          // the legs hang from the moving hips and still reach their feet
          val ankleL = pose.leftLeg.ankle; val ankleR = pose.rightLeg.ankle
          ankleL.x shouldBe frame.left.x +- 1e-6; ankleL.z shouldBe frame.left.z +- 1e-6
          ankleR.x shouldBe frame.right.x +- 1e-6; ankleR.z shouldBe frame.right.z +- 1e-6
        }
    }

  test("the hips move towards the weight foot on every count: leader, Closed")(checkCounts(Position.Closed, Dancer.Leader))
  test("the hips move towards the weight foot on every count: follower, Closed (mirror rule)")(checkCounts(Position.Closed, Dancer.Follower))
  test("the hips move towards the weight foot on every count: leader and follower, Open") {
    checkCounts(Position.Open, Dancer.Leader); checkCounts(Position.Open, Dancer.Follower)
  }
  test("the hips move towards the weight foot on every count: leader and follower, HalfOpen") {
    checkCounts(Position.HalfOpen, Dancer.Leader); checkCounts(Position.HalfOpen, Dancer.Follower)
  }
  test("the hips move towards the weight foot on every count: leader and follower, Cuddle (parallel rule)") {
    checkCounts(Position.Cuddle, Dancer.Leader); checkCounts(Position.Cuddle, Dancer.Follower)
  }
  test("the hips move towards the weight foot on every count: leader and follower, Sweetheart and SieteFollower") {
    for p <- List(Position.Sweetheart, Position.SieteFollower); d <- Dancer.values do checkCounts(p, d)
  }

  test("the leader's hip offset per count (On1): x +3.5/-3.5 cm by the weight foot, z +6 / +3 / -3 / -3 / -6 / -3 / +3 / +3 cm (about the rest stance centre, cap 6 cm)") {
    val pl = player(Position.Open)
    val st = standingPelvis(Position.Open, Dancer.Leader)
    val z  = (0 until 8).map(k => pl.poseAt(k.toDouble).leader.hips.z - st.z).toList
    val tz = (0 until 8).map { k => val l = pl.poseAt(k.toDouble).leader; (l.pelvis + l.torsoOffset).z - st.z }.toList // the drawn torso goes the same way
    val x  = (0 until 8).map(k => pl.poseAt(k.toDouble).leader.hipShift.x).toList
    tz.zip(z).foreach((a, b) => a shouldBe HipMotion.TorsoForwardShare * b +- 1e-9)
    x shouldBe List(0.035, -0.035, 0.035, 0.035, -0.035, 0.035, -0.035, -0.035)
    for (a, e) <- z.zip(List(0.06, 0.03, -0.03, -0.03, -0.06, -0.03, 0.03, 0.03)) do a shouldBe e +- 1e-9
  }

  test("the maximum hip offset over the whole dance (sampled every 0.05 beat, all positions, both dancers) stays within the caps") {
    var maxH = 0.0; var maxLat = 0.0; var maxFwd = 0.0; var maxDip = 0.0; var maxYaw = 0.0
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      for i <- -20 to 340 do
        val pose = dancerPose(pl.poseAt(i / 20.0), d)
        val s = fullHip(p, d, pose)
        val y = pose.hipYaw
        maxH = math.max(maxH, math.hypot(s.x, s.z)); maxLat = math.max(maxLat, math.abs(s.x))
        maxFwd = math.max(maxFwd, math.abs(s.z)); maxDip = math.max(maxDip, -s.y); maxYaw = math.max(maxYaw, math.abs(y))
    info("max horizontal hip offset " + "%.1f".format(maxH * 1000) + " mm (lateral " + "%.1f".format(maxLat * 1000) + ", forward/back " + "%.1f".format(maxFwd * 1000) + "), max dip " + "%.1f".format(maxDip * 1000) + " mm, max rotation " + "%.2f".format(math.toDegrees(maxYaw)) + " deg")
    maxH should be <= HipMotion.MaxHorizontalOffset + 1e-9
    maxLat should be <= HipMotion.LateralShift + 1e-9
    maxFwd should be <= HipMotion.ForwardMax + 1e-9
    maxH should be < 0.10
    maxDip should be < 0.03
    maxYaw should be <= HipMotion.RotationRad + 1e-9
  }

  test("the hand meeting points move with the torso: how far, and every arm still reaches (no arm becomes infeasible) in every position") {
    def worldHand(d: DancerPose, a: ArmPose): Vec3 = Vec3.toWorld(d.placement, a.hand)
    for p <- allPositions do
      val pl = player(p)
      val st = pl.poseAt(-1.0)
      var maxMove = 0.0; var maxElbow = 0.0
      for b <- beats do
        val s = pl.poseAt(b)
        for (d, d0) <- List((s.leader, st.leader), (s.follower, st.follower)) do
          for (a, a0) <- List((d.leftArm, d0.leftArm), (d.rightArm, d0.rightArm)) do
            for (x, x0) <- a.zip(a0) do
              if x0.status == IKStatus.Reached then withClue(p.toString + " beat " + b + ": an arm that reaches in the standing pose still reaches: ") { x.status shouldBe IKStatus.Reached }
              maxMove = math.max(maxMove, worldHand(d, x).distance(worldHand(d0, x0)))
              maxElbow = math.max(maxElbow, Vec3.toWorld(d.placement, x.elbow).distance(Vec3.toWorld(d0.placement, x0.elbow)))
      info(p.toString + ": the hand meeting points move up to " + "%.1f".format(maxMove * 1000) + " mm from the standing pose, the elbows up to " + "%.1f".format(maxElbow * 1000) + " mm")
      maxMove should be < 0.13 // the torsos travel at most 6 cm each in opposite directions
  }

  test("the hip offset is continuous: no jump between 0.05-beat samples, including the lead-in and the loop restart") {
    for p <- List(Position.Closed, Position.Cuddle, Position.Open); d <- Dancer.values do
      val pl = player(p)
      var prev = dancerPose(pl.poseAt(-1.0), d); var b = -0.95
      while b <= 17.0 do
        val now = dancerPose(pl.poseAt(b), d)
        (now.hips - prev.hips).length should be < 0.015
        math.abs(now.hipYaw - prev.hipYaw) should be < math.toRadians(2.5)
        prev = now; b += 0.05
  }

  test("the hand pairs stay joined (gap 0) on every beat of the step, in every position with a hand hold, as the hips move") {
    def hand(d: DancerPose, h: Hand): Option[Vec3] =
      (if h == Hand.Left then d.leftArm else d.rightArm).map(a => Vec3.toWorld(d.placement, a.hand))
    var checked = 0
    for p <- allPositions; hold <- p.handholds.toList; (lh, fh) <- hold.pairs do
      val pl = player(p)
      for b <- beats do
        val s = pl.poseAt(b)
        (hand(s.leader, lh), hand(s.follower, fh)) match
          case (Some(a), Some(c)) =>
            checked += 1
            withClue(p.toString + " " + hold + " leader " + lh + " follower " + fh + " beat " + b + ": ") { a.distance(c) should be < 1e-6 }
          case _ => fail(p.toString + " " + hold + ": a held hand has no arm pose at beat " + b)
    checked should be > 100
    // and the hands do not move relative to the (still) torso: leader's left hand, Cuddle: same place relative to the pelvis on every beat
    val pl = player(Position.Cuddle)
    val h0 = hand(pl.poseAt(-1.0).leader, Hand.Left).get - Vec3.toWorld(pl.poseAt(-1.0).leader.placement, pl.poseAt(-1.0).leader.pelvis)
    for b <- beats do
      val l = pl.poseAt(b).leader
      (hand(l, Hand.Left).get - Vec3.toWorld(l.placement, l.pelvis)).distance(h0) should be < 1e-6
  }

  test("the loop closes: the hips at count 8 are where they are at the start of the next 8-count; the second round repeats the first") {
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      withClue(p.toString + " " + d) {
        for k <- 0 until 8 do
          val a = dancerPose(pl.poseAt(k.toDouble), d); val b = dancerPose(pl.poseAt(k + 8.0), d)
          a.hipShift shouldBe b.hipShift
          a.hipYaw shouldBe b.hipYaw
      }
    val l = dancerPose(player(Position.Open).poseAt(7.0), Dancer.Leader)
    l.hipShift.x shouldBe -HipMotion.LateralShift +- 1e-9
    l.hipOffset.z shouldBe 0.03 +- 1e-9 // count 8: weight on R at home, 6 cm ahead of the rest stance centre
  }

  test("the ending goes back to the standing pose: the hips return to the pelvis (no offset, no rotation) with the closing step") {
    for p <- List(Position.Closed, Position.Cuddle, Position.Open); d <- Dancer.values do
      val pl   = player(p)
      val stop = pl.endBeatAfter(3.2)
      val closed = dancerPose(pl.poseAt(stop + pl.EndBeats, Some(stop)), d)
      withClue(p.toString + " " + d) {
        closed.hipShift.length shouldBe 0.0 +- 1e-9
        closed.hipYaw shouldBe 0.0 +- 1e-9
        closed.hips.distance(closed.pelvis) shouldBe 0.0 +- 1e-9
        closed.pelvis shouldBe StaticPose.of(p).dancer(d).pelvis
      }
  }

  // Marko, 18:27 / 18:37 / 18:49: the upper body travels forward/back MORE than the hips: belly 10.5 cm, head 8.4 cm, shoulders 8 cm
  // (at the hips' 6 cm); the belly clearly more than the shoulders, the head a little more than the shoulders; sideways and yaw stay with the hips.
  test("the shoulders travel 4/3 (8 cm), the head 1.4 (8.4 cm), the belly 1.75 (10.5 cm) of the hips' 6 cm forward/back; belly > head >= shoulders; sideways and yaw stay with the hips") {
    HipMotion.TorsoForwardShare shouldBe 4.0 / 3.0 +- 1e-12
    HipMotion.HeadForwardShare shouldBe 1.4
    HipMotion.BellyForwardShare shouldBe 1.75
    HipMotion.MaxShoulderTravel shouldBe 0.08 +- 1e-12
    HipMotion.MaxHeadTravel shouldBe 0.084 +- 1e-12
    HipMotion.MaxBellyTravel shouldBe 0.105 +- 1e-12
    HipMotion.BellyForwardShare should be > HipMotion.HeadForwardShare
    HipMotion.HeadForwardShare should be > HipMotion.TorsoForwardShare // slightly more than the shoulders ...
    HipMotion.HeadForwardShare - HipMotion.TorsoForwardShare should be < 0.1 // ... but only a little
    HipMotion.TorsoForwardShare should be > 1.0 // more than the hips
    HipMotion.MaxHipsFromTorso shouldBe math.sqrt(0.035 * 0.035 + 0.02 * 0.02) +- 1e-12 // hips: 3.5 cm sideways and 2 cm behind the 8 cm reference
    for z <- List(-0.06, -0.03, -0.01, 0.0, 0.01, 0.03, 0.06) do
      val shift    = Vec3(0.035, -0.01, z)
      val belly    = HipMotion.bellyFollow(shift)
      val shoulder = HipMotion.shoulderFollow(shift)
      val head     = HipMotion.headFollow(shift)
      withClue("z " + z + ": ") {
        for v <- List(belly, shoulder, head) do { v.x shouldBe 0.0; v.y shouldBe 0.0 } // no sideways shift, no dip
        belly.z shouldBe 1.75 * z +- 1e-12
        shoulder.z shouldBe 4.0 / 3.0 * z +- 1e-12
        head.z shouldBe 1.4 * z +- 1e-12
        if z != 0.0 then
          math.abs(belly.z) should be > math.abs(head.z)
          math.abs(head.z) should be > math.abs(shoulder.z)
          math.abs(shoulder.z) should be > math.abs(z) // more than the hips
          for v <- List(belly, shoulder, head) do math.signum(v.z) shouldBe math.signum(z)
      }
    HipMotion.bellyFollow(Vec3(0, 0, 0.06)).z shouldBe 0.105 +- 1e-12     // belly: 10.5 cm
    HipMotion.shoulderFollow(Vec3(0, 0, 0.06)).z shouldBe 0.08 +- 1e-12   // shoulders: 8 cm
    HipMotion.headFollow(Vec3(0, 0, 0.06)).z shouldBe 0.084 +- 1e-12      // head: 8.4 cm
  }

  test("the vertex displacement the renderer applies: the belly's extra in the belly, nothing at the shoulder line, smooth and monotonic in between; the head's extra is the same pure function of the offset") {
    val full = 0.06
    val hs   = (1 - HipMotion.TorsoForwardShare) * full // hipShift.z of a pose whose hips are 6 cm forward (negative: the reference is ahead)
    hs should be < 0.0
    HipMotion.hipOffsetFromShift(hs) shouldBe full +- 1e-12
    val bellyExtra = (HipMotion.BellyForwardShare - HipMotion.TorsoForwardShare) * full // 2.5 cm on top of the 8 cm reference
    bellyExtra shouldBe 0.025 +- 1e-12
    HipMotion.bellyGrade(0.0) shouldBe 1.0
    HipMotion.bellyGrade(HipMotion.BellyTopHeight) shouldBe 1.0 +- 1e-12
    HipMotion.bellyGrade(HipMotion.ShoulderLineHeight) shouldBe 0.0 +- 1e-12
    HipMotion.bellyGrade(0.8) shouldBe 0.0
    HipMotion.upperBodyExtra(hs, 0.05) shouldBe bellyExtra +- 1e-12
    HipMotion.upperBodyExtra(hs, 0.25) shouldBe bellyExtra +- 1e-12
    HipMotion.upperBodyExtra(hs, 0.55) shouldBe 0.0 +- 1e-12   // shoulders: just the reference
    HipMotion.upperBodyExtra(hs, 0.62) shouldBe 0.0 +- 1e-12
    HipMotion.upperBodyExtra(0.0, 0.25) shouldBe 0.0            // no hip offset: nothing
    HipMotion.upperBodyExtra(-hs, 0.25) shouldBe -bellyExtra +- 1e-12 // backwards
    // belly total (reference + extra) = 10.5 cm; shoulders total = 8 cm
    HipMotion.TorsoForwardShare * full + HipMotion.upperBodyExtra(hs, 0.25) shouldBe 0.105 +- 1e-12
    // the head: 0.4 cm on top of the reference, from the same offset, forward/back only
    HipMotion.headExtra(hs) shouldBe 0.004 +- 1e-12
    HipMotion.headExtra(0.0) shouldBe 0.0
    HipMotion.headExtra(-hs) shouldBe -0.004 +- 1e-12
    HipMotion.TorsoForwardShare * full + HipMotion.headExtra(hs) shouldBe 0.084 +- 1e-12
    // monotonic and continuous from belly to shoulder
    val hts = (0 to 70).map(_ / 100.0)
    val es  = hts.map(h => HipMotion.upperBodyExtra(hs, h))
    es.zip(es.tail).foreach((a, b) => a should be >= b - 1e-15)
    es.zip(es.tail).foreach((a, b) => math.abs(a - b) should be < 0.07 * bellyExtra + 1e-12)
    val mid = HipMotion.upperBodyExtra(hs, 0.425)
    mid should be > 0.0; mid should be < bellyExtra
  }

  test("on every beat of every position the belly travels 1.75, the head 1.4 and the shoulders 4/3 of the hips' forward/back offset (the rendered torso, pure): belly > head > shoulders > hips") {
    var maxBelly = 0.0; var maxHead = 0.0; var maxShoulder = 0.0
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      val st = standingPelvis(p, d)
      for b <- beats do
        val pose = dancerPose(pl.poseAt(b), d)
        val full = pose.hips.z - st.z // the hips' forward/back offset
        withClue(p.toString + " " + d + " beat " + b + ": ") {
          math.abs(full) should be <= HipMotion.ForwardMax + 1e-9
          val ref      = (pose.pelvis + pose.torsoOffset).z - st.z // the drawn torso
          val belly    = ref + HipMotion.upperBodyExtraFor(pose.hipOffset.z, 0.20)
          val shoulder = ref + HipMotion.upperBodyExtraFor(pose.hipOffset.z, ArmProportions.ShoulderHeight)
          val head     = ref + HipMotion.headExtraFor(pose.hipOffset.z)
          belly shouldBe 1.75 * full +- 1e-9
          shoulder shouldBe 4.0 / 3.0 * full +- 1e-9
          head shouldBe 1.4 * full +- 1e-9
          if math.abs(full) > 1e-6 then
            math.abs(belly) should be > math.abs(head)
            math.abs(head) should be > math.abs(shoulder)
            math.abs(shoulder) should be > math.abs(full)
          maxBelly = math.max(maxBelly, math.abs(belly)); maxHead = math.max(maxHead, math.abs(head)); maxShoulder = math.max(maxShoulder, math.abs(shoulder))
          // the shoulder joint, the arm anchors and the reference agree: no mismatch for the arms and holds
          // (the drawn shoulder line: the arms are re-solved from it to the same hands, BodyMotion)
          (BodyAnchors.shoulderLocal(pose, Hand.Left) + pose.torsoOffset).z - st.z shouldBe shoulder +- 1e-9
          // forward/back only: sideways and height of the reference unchanged, the hips carry the sideways shift and the rotation
          pose.pelvis.x shouldBe st.x +- 1e-12
          pose.pelvis.y shouldBe st.y +- 1e-12
        }
    info("max forward/back travel: belly " + "%.1f".format(maxBelly * 100) + " cm, head " + "%.1f".format(maxHead * 100) + " cm, shoulders " + "%.1f".format(maxShoulder * 100) + " cm")
    maxBelly shouldBe 0.105 +- 1e-9
    maxHead shouldBe 0.084 +- 1e-9
    maxShoulder shouldBe 0.08 +- 1e-9
  }

  test("the hip motion itself is unchanged (3.5 cm side, 6 cm forward/back, 8 degrees): the hips are where they always were") {
    HipMotion.LateralShift shouldBe 0.035
    HipMotion.ForwardMax shouldBe 0.06
    HipMotion.RotationDeg shouldBe 8.0
    for p <- allPositions; d <- Dancer.values do
      val pl = player(p)
      for b <- beats do
        val pose = dancerPose(pl.poseAt(b), d)
        val hip  = fullHip(p, d, pose)
        withClue(p.toString + " " + d + " beat " + b + ": ") {
          math.abs(hip.x) should be <= 0.035 + 1e-9
          math.abs(hip.z) should be <= 0.06 + 1e-9
          math.abs(pose.hipYaw) should be <= math.toRadians(8.0) + 1e-9
        }
  }

