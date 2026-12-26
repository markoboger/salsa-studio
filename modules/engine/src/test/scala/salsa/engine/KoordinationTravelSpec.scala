package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Koordination with a direction (Adelante / Atras: every step a third-step on, KS-67), the hip tilt, the "Richtung" dropdown rules. */
class KoordinationTravelSpec extends AnyFunSuite with Matchers:
  import CoordinationTravel.*

  private def tl(t: CoordinationTravel, pos: Position = Position.Closed): Timeline =
    Timeline.compileOrThrow(Koordination.figure(pos, t))
  private val inPlace = tl(InPlace)
  private val Third   = Timeline.CellSize / 3.0 // 0.08 m: one third of the basic step's one cell

  /** The leader's foot z on every frame (after count 1..8) relative to the in-place Koordination (same offsets). */
  private def dz(t: CoordinationTravel, d: Dancer, f: Foot): Vector[Double] =
    val a = tl(t); val b = inPlace
    (0 until 8).map(i => a.frame(i).dancer(d).foot(f).z - b.frame(i).dancer(d).foot(f).z).toVector

  private def near(a: Vector[Double], b: Vector[Double]): Unit =
    a.zip(b).foreach((x, y) => x shouldBe y +- 1e-9)

  test("the third-step: the basic step's normal forward step is one cell (0.24 m), a third is 0.08 m") {
    BasicStep.forward shouldBe 1.0
    Timeline.CellSize shouldBe 0.24
    Koordination.TravelCells shouldBe (1.0 / 3.0) +- 1e-12
    Koordination.TravelMetres shouldBe 0.08 +- 1e-12
  }

  test("Adelante: EVERY step goes one third forward, no foot returns to the start (frames of the first bar)") {
    near(dz(Forward, Dancer.Leader, Foot.Left),  Vector(1, 1, 2, 2, 2, 3, 3, 3).map(_ * Third))
    near(dz(Forward, Dancer.Leader, Foot.Right), Vector(0, 1, 1, 1, 2, 2, 3, 3).map(_ * Third))
  }

  test("Atras is the same backward") {
    near(dz(Backward, Dancer.Leader, Foot.Left),  Vector(1, 1, 2, 2, 2, 3, 3, 3).map(-_ * Third))
    near(dz(Backward, Dancer.Leader, Foot.Right), Vector(0, 1, 1, 1, 2, 2, 3, 3).map(-_ * Third))
  }

  private def lz(p: TimelinePlayer, beat: Double, d: Dancer, f: Foot): Double =
    // the foot in the dancer's start frame: its local position plus the body's glide (the placement moves with the travel)
    val fp = p.footPoseAt(beat, d); (if f == Foot.Left then fp.left else fp.right).z + p.travelProgress(beat, d).z

  test("per step: on every stepping count exactly one leader foot moves, exactly one third-step in the direction; also across the bar seam") {
    for t <- List(Forward, Backward) do
      val p = TimelinePlayer(tl(t))
      for k <- 0 until 32 do
        val moves = List(Foot.Left, Foot.Right).map(f => lz(p, k + 1.0, Dancer.Leader, f) - lz(p, k.toDouble, Dancer.Leader, f))
        val count = (k + 1) % 8 + 1 // the count landing on beat k + 1
        withClue(t.toString + " beat " + k + " -> count " + count + ": ") {
          if count == 4 || count == 8 then moves.foreach(_ shouldBe 0.0 +- 1e-9)
          else
            moves.count(m => math.abs(m) > 1e-9) shouldBe 1
            moves.find(m => math.abs(m) > 1e-9).get shouldBe (t.sign * Third) +- 1e-9
        }
  }

  test("per bar: the couple travels one cell (0.24 m) per 8-count and keeps accumulating, Atras the same backward") {
    Koordination.cellsPerBar(Forward) shouldBe 1.0 +- 1e-12
    Koordination.cellsPerBar(Backward) shouldBe -1.0 +- 1e-12
    Koordination.cellsPerBar(InPlace) shouldBe 0.0
    for t <- List(Forward, Backward) do
      val p = TimelinePlayer(tl(t))
      p.travels shouldBe true
      p.loopShift(Dancer.Leader).z shouldBe (t.sign * 0.24) +- 1e-12
      p.loopShift(Dancer.Follower).z shouldBe (-t.sign * 0.24) +- 1e-12 // her own frame faces him: the same world direction
      for m <- 0 to 6; f <- List(Foot.Left, Foot.Right); i <- 0 until 8 do
        lz(p, 8.0 * m + i, Dancer.Leader, f) - lz(p, i.toDouble, Dancer.Leader, f) shouldBe (t.sign * 0.24 * m) +- 1e-9
  }

  test("no return home: over many bars the feet only ever move in the direction of travel") {
    for t <- List(Forward, Backward); f <- List(Foot.Left, Foot.Right) do
      val p  = TimelinePlayer(tl(t))
      val zs = (0 to 64 * 4).map(i => t.sign * lz(p, i / 4.0, Dancer.Leader, f))
      zs.sliding(2).foreach(w => w(1) should be >= (w(0) - 1e-9))
      zs.last - zs.head shouldBe 1.92 +- 1e-9 // 8 bars of 0.24 m
  }

  test("in place and every other figure do not travel: the bars repeat exactly") {
    for fg <- List(Koordination.figure(Position.Closed), BasicStep.figure(Position.Closed), Cucaracha.figure(Position.Closed), Guapea.figure(Position.Closed)) do
      val p = TimelinePlayer(Timeline.compileOrThrow(fg))
      p.travels shouldBe false
      p.travelAt(37.0) shouldBe Vec2(0, 0)
      for b <- (0 to 16).map(_ * 0.5); d <- Dancer.values do p.footPoseAt(b + 24.0, d) shouldBe p.footPoseAt(b, d)
  }

  test("a travel counts its bars from its origin (the bar of the switch); On2 travels just as smoothly") {
    val p = TimelinePlayer(tl(Forward))
    val q = p.withOrigin(40.0)
    for b <- (0 to 16).map(_ * 0.5); d <- Dancer.values do q.footPoseAt(40.0 + b, d) shouldBe p.footPoseAt(b, d)
    val on2 = TimelinePlayer(Timeline.compileOrThrow(Koordination.figure(Position.Closed, Forward), Timing.On2))
    val zs = (0 to 32 * 8).map(i => lz(on2, i / 8.0, Dancer.Leader, Foot.Left))
    zs.sliding(2).foreach(w => w(1) should be >= (w(0) - 1e-9))
    (lz(on2, 24.0, Dancer.Leader, Foot.Left) - lz(on2, 8.0, Dancer.Leader, Foot.Left)) shouldBe 0.48 +- 1e-9
  }

  test("the camera follows: travelAt grows smoothly by one cell per bar along the slot, and stops at the ending") {
    val p = TimelinePlayer(tl(Forward))
    p.travelAt(0.0).length shouldBe 0.0 +- 1e-12
    p.travelAt(8.0).length shouldBe 0.24 +- 1e-9
    p.travelAt(20.0).length shouldBe 0.60 +- 1e-9
    p.travelAt(20.0, endAt = Some(16.0)).length shouldBe 0.48 +- 1e-9
    // it points where his feet go in the world
    val w0 = Vec3.toWorld(p.poseAt(7.0).leader.placement, p.poseAt(7.0).leader.leftLeg.ankle)
    val w1 = Vec3.toWorld(p.poseAt(15.0).leader.placement, p.poseAt(15.0).leader.leftLeg.ankle)
    val tr = p.travelAt(15.0) - p.travelAt(7.0)
    (w1.x - w0.x) shouldBe tr.x +- 1e-9
    (w1.z - w0.z) shouldBe tr.z +- 1e-9
    TravelView.floorOffset(Vec2(0.70, -0.25)) shouldBe Vec2(0.96 - 0.48, -0.48)
    TravelView.cameraDelta(Vec2(1, 2), Vec2(1.5, 2)) shouldBe Vec2(0.5, 0)
  }

  test("the follower follows mirrored: when he goes forward she goes back by the same third, with the opposite foot") {
    for t <- List(Forward, Backward) do
      near(dz(t, Dancer.Follower, Foot.Right), dz(t, Dancer.Leader, Foot.Left).map(-_))
      near(dz(t, Dancer.Follower, Foot.Left), dz(t, Dancer.Leader, Foot.Right).map(-_))
  }

  test("the dancers stay face to face at the same distance: stepping feet and bodies keep their distance on every beat") {
    for t <- List(Forward, Backward) do
      val player = TimelinePlayer(tl(t))
      val base   = TimelinePlayer(inPlace)
      def feet(p: ScenePose) = Vec3.toWorld(p.leader.placement, p.leader.leftLeg.ankle).distance(Vec3.toWorld(p.follower.placement, p.follower.rightLeg.ankle))
      def body(p: ScenePose) = Vec3.toWorld(p.leader.placement, p.leader.pelvis).distance(Vec3.toWorld(p.follower.placement, p.follower.pelvis))
      for b <- (0 to 96).map(_ * 0.25) do
        withClue(t.toString + " beat " + b) {
          // on a whole beat the feet are on their targets: the stepping feet are as far apart as in place
          if b == b.floor then feet(player.poseAt(b)) shouldBe feet(base.poseAt(b)) +- 1e-6
          // the bodies (torso references) keep the distance the in-place Koordination has: his body forward = her body back
          body(player.poseAt(b)) shouldBe body(base.poseAt(b)) +- 1e-6
        }
  }

  test("Koordination in place is exactly what it was, and the direction touches no other figure") {
    Koordination.figure(Position.Closed, InPlace) shouldBe Koordination.figure(Position.Closed)
    Koordination.counts(InPlace) shouldBe Koordination.Counts
    val others = List(BasicStep.figure(Position.Closed), Cucaracha.figure(Position.Closed), Guapea.figure(Position.Closed))
    for f <- others; t <- CoordinationTravel.values do Koordination.withTravel(f, t) shouldBe f
    Koordination.withTravel(Koordination.figure(Position.Closed), InPlace) shouldBe Koordination.figure(Position.Closed)
    Koordination.withTravel(Koordination.figure(Position.Closed), Forward) shouldBe Koordination.figure(Position.Closed, Forward)
    // it stays a Koordination (so the heels and the hip tilt apply)
    Koordination.isKoordination(Koordination.figure(Position.Closed, Backward).name) shouldBe true
  }

  test("the heels of the Koordination are the same in every direction") {
    val a = TimelinePlayer(inPlace)
    for t <- List(Forward, Backward); d <- List(Dancer.Leader, Dancer.Follower); b <- (0 to 16).map(_ * 0.5) do
      TimelinePlayer(tl(t)).heelAnglesAt(b, d) shouldBe a.heelAnglesAt(b, d)
  }

  test("the arms stay reachable while the couple travels (the shoulders keep their distance)") {
    for t <- List(Forward, Backward); b <- (0 to 16).map(_ * 0.5) do
      val p = TimelinePlayer(tl(t)).poseAt(b)
      for d <- List(p.leader, p.follower); a <- List(d.leftArm, d.rightArm).flatten do a.status shouldBe IKStatus.Reached
  }

  // ---- hip tilt ----
  private val untilted = TimelinePlayer(inPlace.copy(figureName = "Koordination (no tilt)"))
  private val tilted   = TimelinePlayer(inPlace)
  private def hipY(p: DancerPose, s: Double): Double = (if s > 0 then p.leftLeg.hip else p.rightLeg.hip).y

  test("hip tilt: 5.5 degrees, the weighted hip up and the other side down; level with the weight in the middle") {
    HipTilt.TiltDeg shouldBe 5.5 +- 1e-12
    HipTilt.TiltDeg should (be >= 5.0 and be <= 6.0)
    HipTilt.roll(0.0) shouldBe math.toRadians(5.5) +- 1e-12
    HipTilt.roll(1.0) shouldBe -math.toRadians(5.5) +- 1e-12
    HipTilt.roll(0.5) shouldBe 0.0 +- 1e-12
  }

  test("hip tilt per weighted leg: left hip up on a weight on the left, right hip up on the right; both dancers by their own weight") {
    for b <- List(0.0, 1.0, 2.0, 4.0, 5.0, 6.0, 7.0) do
      val p = tilted.poseAt(b)
      for d <- List(p.leader, p.follower) do
        val lift = d.leftLeg.hip.y - d.rightLeg.hip.y
        withClue("beat " + b + " weightOnRight " + d.weightOnRight) {
          d.hipRoll shouldBe HipTilt.roll(d.weightOnRight) +- 1e-12
          if d.weightOnRight == 0.0 then
            d.hipRoll should be > 0.0
            lift should be > 0.0
          if d.weightOnRight == 1.0 then
            d.hipRoll should be < 0.0
            lift should be < 0.0
          // the hip line is tilted by exactly the roll (the hips are 2 * HipHalfWidth apart)
          lift shouldBe (2 * Proportions.HipHalfWidth * math.sin(d.hipRoll)) +- 1e-9
        }
    // the leader's weight is on the left on count 1 (beat 0) and on the right on count 2 (beat 1)
    tilted.poseAt(0.0).leader.hipRoll should be > 0.0
    tilted.poseAt(1.0).leader.hipRoll should be < 0.0
    tilted.poseAt(0.0).follower.hipRoll should be < 0.0
  }

  test("hip tilt: the torso stays level and still, the 8 degree yaw, the feet and the heels are unchanged") {
    HipTilt.ChestRollDeg should be <= 1.0
    for b <- (0 to 32).map(_ * 0.25); who <- List(Dancer.Leader, Dancer.Follower) do
      val t = tilted.poseAt(b); val u = untilted.poseAt(b)
      val (x, y) = if who == Dancer.Leader then (t.leader, u.leader) else (t.follower, u.follower)
      withClue("beat " + b + " " + who) {
        x.pelvis shouldBe y.pelvis            // the torso reference: chest, shoulders, head
        x.hipShift shouldBe y.hipShift
        x.hipYaw shouldBe y.hipYaw            // the 8 degree yaw
        x.leftArm shouldBe y.leftArm          // arms hang from the (unchanged) shoulders
        x.rightArm shouldBe y.rightArm
        x.leftLeg.ankle shouldBe y.leftLeg.ankle // the feet stay
        x.rightLeg.ankle shouldBe y.rightLeg.ankle
        // the hip joints move by at most HipHalfWidth * sin(tilt) = 8.6 mm
        math.abs(x.leftLeg.hip.y - y.leftLeg.hip.y) should be <= 0.0087
        math.abs(x.rightLeg.hip.y - y.rightLeg.hip.y) should be <= 0.0087
        x.leftLeg.hip.distance(x.leftLeg.ankle) should be < (Proportions.Thigh + Proportions.Shin)
        x.rightLeg.hip.distance(x.rightLeg.ankle) should be < (Proportions.Thigh + Proportions.Shin)
      }
    // the hip yaw is still 8 degrees on the weighted foot
    tilted.poseAt(0.0).leader.hipYaw shouldBe math.toRadians(8.0) +- 1e-9
  }

  test("hip tilt belongs to the Koordination only: every other figure has level hips") {
    for f <- List(BasicStep.figure(Position.Closed), Cucaracha.figure(Position.Closed), Guapea.figure(Position.Closed)) do
      val p = TimelinePlayer(Timeline.compileOrThrow(f))
      for b <- (0 to 16).map(_ * 0.5) do
        p.poseAt(b).leader.hipRoll shouldBe 0.0
        p.poseAt(b).follower.hipRoll shouldBe 0.0
  }

  test("hip tilt also in Adelante and Atras, and in Open") {
    for t <- CoordinationTravel.values; pos <- List(Position.Closed, Position.Open) do
      val p = TimelinePlayer(tl(t, pos)).poseAt(0.0)
      p.leader.hipRoll should be > 0.0
  }

  // ---- the Richtung dropdown ----
  test("Richtung options: am Platz (default), Adelante, Atras, in this order, with a value round trip") {
    TravelChoice.Options.map(_._2) shouldBe Vector("\u2014 in place \u2014", "Adelante", "Atr\u00e1s")
    TravelChoice.Options.map(_._1) shouldBe Vector(InPlace, Forward, Backward)
    TravelChoice.Default shouldBe InPlace
    for (t, l) <- TravelChoice.Options do
      TravelChoice.label(t) shouldBe l
      TravelChoice.parse(TravelChoice.value(t)) shouldBe Some(t)
      TravelChoice.parse(l) shouldBe Some(t)
    TravelChoice.parse("Nowhere") shouldBe None
  }

  test("Richtung is enabled only while the Step is Koordination, greyed out otherwise") {
    TravelChoice.isAvailable("Koordination") shouldBe true
    TravelChoice.isDisabled("Koordination") shouldBe false
    for n <- List("BasicStep", "Cucaracha", "Guapea", "") do
      TravelChoice.isAvailable(n) shouldBe false
      TravelChoice.isDisabled(n) shouldBe true
  }

  test("Richtung is stored like the other dropdowns and kept while it is disabled") {
    for t <- CoordinationTravel.values do
      val s = PlaybackState.Default.copy(figure = "BasicStep", travel = t) // disabled for this step, value kept
      PlaybackState.decode(PlaybackState.encode(s)).map(_.travel) shouldBe Some(t)
      TravelChoice.isDisabled(s.figure) shouldBe true
    PlaybackState.encode(PlaybackState.Default) should not include "tr="
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1").map(_.travel) shouldBe Some(InPlace)
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;tr=Nowhere").map(_.travel) shouldBe Some(InPlace)
  }

  test("a Richtung change while playing waits for the bar end (BarSwitch); paused it applies at once") {
    val now     = Selection(Timing.On1, "Koordination", None, HandHold.LeftRight, InPlace)
    val chosen  = now.copy(travel = Forward)
    val playing = BarSwitch(now).started.choose(chosen, playing = true)
    playing.applied shouldBe now
    playing.pending shouldBe Some(chosen)
    playing.shown shouldBe chosen
    // inside the bar nothing switches
    val (b1, a1) = playing.tick(3.0)
    val (b2, a2) = b1.tick(7.9)
    a1 shouldBe None
    a2 shouldBe None
    // after count 8 the new direction is applied exactly at the boundary
    val (b3, a3) = b2.tick(8.1)
    a3 shouldBe Some(chosen)
    b3.applied shouldBe chosen
    b3.pending shouldBe None
    // paused: applied at once
    BarSwitch(now).choose(chosen, playing = false).applied shouldBe chosen
    // choosing the applied direction again cancels the pending one
    playing.choose(now, playing = true).pending shouldBe None
    // the selection without a direction is as before (default InPlace)
    Selection(Timing.On1, "BasicStep", None, HandHold.LeftRight).travel shouldBe InPlace
  }
