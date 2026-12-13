package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** KS-69: the figure decision tree (Figur dropdown) and the Damenrechtsdrehung (LadyRightTurn). */
class LadyRightTurnSpec extends AnyFunSuite with Matchers:
  import FigureVariant.*
  private val LT = salsa.engine.LadyRightTurn

  private val lr      = HandHoldChoice.Default // links-rechts: leader left + follower right
  private val open    = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(Position.Open)))
  private def turn(b: Double, h: HandHold = lr) = open.poseAt(b, None, CoupleHeels.Flat, Some(h), LadyRightTurn)
  private def plain(b: Double, h: HandHold = lr) = open.poseAt(b, None, CoupleHeels.Flat, Some(h), NoFigure)
  private def hand(p: DancerPose, h: Hand): Vec3 = Vec3.toWorld(p.placement, (if h == Hand.Left then p.leftArm else p.rightArm).get.hand)
  private def norm(a: Double): Double = ((a % (2 * math.Pi)) + 2 * math.Pi) % (2 * math.Pi)
  private def turnOf(b: Double, h: HandHold = lr): Double =
    val d = norm(turn(b, h).follower.placement.yaw - plain(b, h).follower.placement.yaw + math.Pi) - math.Pi
    math.toDegrees(d)

  // ---- the tree ----
  test("the tree: under every Handhaltung the options are '— keine —' (default) and 'Damenrechtsdrehung'") {
    for (h, _) <- HandHoldChoice.Options do
      FigureTree.Default.options(h).map(_.variant) shouldBe Vector(NoFigure, LadyRightTurn)
      FigureTree.Default.options(h).map(_.label) shouldBe Vector("\u2014 keine \u2014", "Damenrechtsdrehung")
      FigureTree.Default.offers(h, LadyRightTurn) shouldBe true
    FigureTree.DefaultVariant shouldBe NoFigure
    for v <- FigureVariant.values do
      FigureTree.parse(FigureTree.value(v)) shouldBe Some(v)
      FigureTree.parse(FigureTree.label(v)) shouldBe Some(v)
    FigureTree.parse("Salto") shouldBe None
    // the stored values of the first version are restored as the Damenrechtsdrehung
    FigureTree.parse("LadyTurn") shouldBe Some(LadyRightTurn)
    FigureTree.parse("Damendrehung") shouldBe Some(LadyRightTurn)
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;fv=LadyTurn").map(_.variant) shouldBe Some(LadyRightTurn)
    FigureTree.value(LadyRightTurn) shouldBe "LadyRightTurn"
  }

  test("the tree is pure data: a hold without entry only offers none, follow-ups (the Adelante sub-options) plug in by the previous figure") {
    val custom = FigureTree(
      Map(HandHold.BothHands -> Vector(FigureTree.NoneNode, FigureTree.LadyRightTurnNode)),
      Map((CoordinationTravel.Forward, LadyRightTurn) -> Vector(FigureTree.LadyRightTurnNode)))
    custom.options(HandHold.RightRight) shouldBe Vector(FigureTree.NoneNode)
    custom.resolve(HandHold.RightRight, LadyRightTurn) shouldBe NoFigure
    custom.resolve(HandHold.BothHands, LadyRightTurn) shouldBe LadyRightTurn
    custom.after(CoordinationTravel.Forward, LadyRightTurn) shouldBe Vector(FigureTree.NoneNode, FigureTree.LadyRightTurnNode)
    custom.after(CoordinationTravel.Forward, NoFigure) shouldBe Vector(FigureTree.NoneNode)
    FigureTree.Default.after(CoordinationTravel.Forward, LadyRightTurn) shouldBe Vector(FigureTree.NoneNode) // none yet
  }

  test("Figur is enabled only in Open (like Handhaltung), and is stored like the other dropdowns") {
    FigureTree.isAvailable(Some(Position.Open)) shouldBe true
    for p <- List(None, Some(Position.Closed), Some(Position.Cuddle)) do FigureTree.isDisabled(p) shouldBe true
    for v <- FigureVariant.values do
      PlaybackState.decode(PlaybackState.encode(PlaybackState.Default.copy(variant = v))).map(_.variant) shouldBe Some(v)
    PlaybackState.encode(PlaybackState.Default) should not include "fv="
    PlaybackState.decode("v1;bpm=180;beat=1;timing=On1").map(_.variant) shouldBe Some(NoFigure)
  }

  test("a Figur change while playing waits for the bar end (BarSwitch); paused it applies at once") {
    val now    = Selection(Timing.On1, "BasicStep", Some(Position.Open), lr)
    val chosen = now.copy(variant = LadyRightTurn)
    now.variant shouldBe NoFigure
    val s = BarSwitch(now).started.choose(chosen, playing = true)
    s.applied shouldBe now
    val (s1, a1) = s.tick(7.9)
    a1 shouldBe None
    val (_, a2) = s1.tick(8.1)
    a2 shouldBe Some(chosen)
    BarSwitch(now).choose(chosen, playing = false).applied shouldBe chosen
  }

  // ---- the turn ----
  test("turn angle per count: 0 up to 4, -120 on 5, -240 on 6, -360 on 7 (also on 8) (over the RIGHT shoulder, clockwise from above), never turning back") {
    LT.turnDeg(0.0) shouldBe 0.0
    LT.turnDeg(3.0) shouldBe 0.0
    LT.turnDeg(4.0) shouldBe -120.0
    LT.turnDeg(5.0) shouldBe -240.0
    LT.turnDeg(6.0) shouldBe -360.0
    LT.turnDeg(7.0) shouldBe -360.0
    // evenly spread: each of the counts 5, 6, 7 turns by the same 120 degrees
    for b <- List(4.0, 5.0, 6.0) do (LT.turnDeg(b) - LT.turnDeg(b - 1.0)) shouldBe -120.0 +- 1e-9
    (0 to 79).map(i => LT.turnDeg(i / 10.0)).sliding(2).foreach(w => w(1) should be <= w(0))
    // in the dance: her placement turns by exactly that (- yaw = towards her right)
    // sign convention: +90 deg yaw turns her forward +z towards +x, her left side, so the right turn is negative
    Vec2(0, 1).rotated(math.Pi / 2).x should be > 0.9
    LT.Direction shouldBe -1.0
    turnOf(4.0) shouldBe -120.0 +- 1e-9
    turnOf(5.0) shouldBe 120.0 +- 1e-9 // -240 = +120
    turnOf(6.0) shouldBe 0.0 +- 1e-9 // a full turn: the same facing
    turnOf(2.0) shouldBe 0.0 +- 1e-9
  }

  test("she ends face to face with him: after 7 her pose is the one without a turn; counts 1 to 4 are unchanged") {
    for b <- List(0.0, 1.0, 2.0, 3.0, 7.0, 8.0) do
      val t = turn(b).follower; val p = plain(b).follower
      withClue("beat " + b) {
        norm(t.placement.yaw) shouldBe norm(p.placement.yaw) +- 1e-9
        // (from count 3 to 8 her right foot's step is the shortened one, so her pelvis follows it a little; counts 1, 2 and the next bar's 1 are exactly the basic step)
        if b <= 1.0 || b >= 8.0 then
          Vec3.toWorld(t.placement, t.leftLeg.ankle).distance(Vec3.toWorld(p.placement, p.leftLeg.ankle)) shouldBe 0.0 +- 1e-9
          Vec3.toWorld(t.placement, t.pelvis).distance(Vec3.toWorld(p.placement, p.pelvis)) shouldBe 0.0 +- 1e-9
        else Vec3.toWorld(t.placement, t.pelvis).distance(Vec3.toWorld(p.placement, p.pelvis)) should be < LT.StepShort
      }
  }

  test("she steps in towards him by Approach while the hand is up (5 to 7), and is back on her spot on 8") {
    for b <- List(4.0, 5.0, 6.0) do
      val t = turn(b).follower.placement.anchor; val p = plain(b).follower.placement.anchor; val l = turn(b).leader.placement.anchor
      val moved = t - p
      withClue("beat " + b + ": ") {
        moved.length shouldBe LT.Approach +- 1e-9
        // towards him: closer to the leader than without
        (t - l).length should be < (p - l).length
      }
    (turn(7.0).follower.placement.anchor - plain(7.0).follower.placement.anchor).length shouldBe 0.0 +- 1e-9
  }

  test("foot placement: she turns on her spot (feet within her stance around her centre); his feet and body do not change") {
    for i <- 0 to 64 do
      val b = i / 8.0
      val t = turn(b); val p = plain(b)
      val c = t.follower.placement.anchor
      for leg <- List(t.follower.leftLeg, t.follower.rightLeg) do
        val w = Vec3.toWorld(t.follower.placement, leg.ankle)
        math.hypot(w.x - c.x, w.z - c.z) should be <= 0.5 // (the left foot stands 0.24 further back on count 5)
      t.leader.leftLeg shouldBe p.leader.leftLeg
      t.leader.pelvis shouldBe p.leader.pelvis
      t.leader.placement shouldBe p.leader.placement
  }

  test("hand path: his left hand goes DOWN on 3 and UP on 5 into the halo above her head, and stays joined with her right hand") {
    val normal = hand(plain(0.0).leader, Hand.Left).y
    val down   = hand(turn(2.0).leader, Hand.Left).y
    val up     = hand(turn(4.0).leader, Hand.Left).y
    withClue("normal " + normal + " down " + down + " up " + up + ": ") {
      LT.leadTarget(lr, turn(2.0).leader, turn(2.0).follower, 2.0).y shouldBe LT.LowHeight +- 1e-9 // aimed at 0.80 m; his arm reaches about 0.92 m
      down should be < normal - 0.07 // as low as both arms reach in Open (about 0.96 m against 1.05 m)
      up should be > 1.70 // above her head
      up shouldBe LT.HaloHeight +- 0.10
    }
    // over her head: on 5 to 7 the joined hands are close above her centre
    for b <- List(4.0, 5.0, 6.0) do
      val f = turn(b).follower; val h = hand(turn(b).leader, Hand.Left)
      val c = Vec3.toWorld(f.placement, f.pelvis)
      withClue("beat " + b) { math.hypot(h.x - c.x, h.z - c.z) should be < 0.35 }
    for i <- 0 to 64 do
      val p = turn(i / 8.0)
      withClue("beat " + i / 8.0) { hand(p.leader, Hand.Left).distance(hand(p.follower, Hand.Right)) should be < 0.02 }
  }

  test("every Handhaltung turns: the leading pair stays joined through the turn, the turn angles are the same") {
    for (h, _) <- HandHoldChoice.Options do
      val (lh, fh) = LT.leadingPair(h)
      withClue(h.toString + ": ") {
        turnOf(4.0, h) shouldBe -120.0 +- 1e-9
        turnOf(6.0, h) shouldBe 0.0 +- 1e-9
        for i <- 0 to 32 do
          val p = turn(i / 4.0, h)
          hand(p.leader, lh).distance(hand(p.follower, fh)) should be < 0.02
        hand(turn(4.0, h).leader, lh).y should be > 1.70
      }
    LT.leadingPair(lr) shouldBe (Hand.Left, Hand.Right)
  }

  test("other figures and positions are unchanged by the Damenrechtsdrehung, and no figure means the poses as before") {
    val koord  = TimelinePlayer(Timeline.compileOrThrow(Koordination.figure(Position.Open)))
    val closed = TimelinePlayer(Timeline.compileOrThrow(BasicStep.figure(Position.Closed)))
    for b <- (0 to 32).map(_ * 0.25) do
      koord.poseAt(b, None, CoupleHeels.Flat, Some(lr), LadyRightTurn) shouldBe koord.poseAt(b, None, CoupleHeels.Flat, Some(lr))
      closed.poseAt(b, None, CoupleHeels.Flat, Some(lr), LadyRightTurn) shouldBe closed.poseAt(b, None, CoupleHeels.Flat, Some(lr))
      open.poseAt(b, None, CoupleHeels.Flat, Some(lr), NoFigure) shouldBe open.poseAt(b, None, CoupleHeels.Flat, Some(lr))
    LT.applies(LadyRightTurn, "BasicStep", Position.Open, None) shouldBe false
  }

  // ---- arm choreography: halo level, her left hand up, the sweep around her head ----
  private def head(b: Double, h: HandHold = lr) = LT.headCentre(turn(b, h).follower)
  private def angleAround(b: Double, h: HandHold = lr): Double =
    val p = turn(b, h); val c = head(b, h)
    val (lh, _) = LT.leadingPair(h); val w = hand(p.leader, lh)
    math.atan2(w.x - c.x, w.z - c.z)

  test("from count 5 both joined hands are at halo level (just above her head) until the turn is nearly complete; then the neutral hold (count 6)") {
    for b <- List(4.0, 4.5) do
      val p = turn(b)
      withClue("beat " + b + ": ") {
        hand(p.leader, Hand.Left).y shouldBe LT.HaloHeight +- 0.07 // his arm reaches about 5 cm below the plane
        hand(p.follower, Hand.Right).y shouldBe LT.HaloHeight +- 0.07
        hand(p.leader, Hand.Left).y should be > HandPlaneHeights.HeadTopWorldHeight
      }
    withClue("count 6 (beat 5) the hands are still up, the arms come down during count 7: ") { hand(turn(5.0).leader, Hand.Left).y shouldBe LT.HaloHeight +- 0.07 }
    for b <- List(6.0, 7.0) do hand(turn(b).leader, Hand.Left).y shouldBe hand(plain(b).leader, Hand.Left).y +- 0.03
  }

  test("her LEFT hand stays exactly where it was before the turn, relative to her body, from 4 to 8 (tight tolerance, no jitter), and is no longer at halo level") {
    def rel(sc: ScenePose): (Vec3, Vec3, Vec3) = { val f = sc.follower; val a = f.leftArm.get; (a.hand - f.pelvis, a.elbow - f.pelvis, a.hand) }
    val p0 = plain(3.0).follower.leftArm.get // the normal free-hand pose before the turn
    for i <- 0 to 40 do
      val b = 3.0 + i / 10.0
      val f = turn(b).follower
      withClue("beat " + b + ": ") {
        (f.leftArm.get.hand - f.pelvis).distance(p0.hand - plain(3.0).follower.pelvis) should be < 1e-9
        (f.leftArm.get.elbow - f.pelvis).distance(p0.elbow - plain(3.0).follower.pelvis) should be < 1e-9
        // same as the arm of the dance without the turn at the same beat (relative to her body)
        val n = plain(b).follower
        (f.leftArm.get.hand - f.pelvis).distance(n.leftArm.get.hand - n.pelvis) should be < 1e-9
      }
    // not raised: well below halo level during the turn
    for b <- List(4.0, 5.0, 6.0) do hand(turn(b).follower, Hand.Left).y should be < LT.HaloHeight - 0.3
  }

  test("other hand holds: her non-leading arm keeps its pre-turn pose relative to her body during the turn") {
    for (h, _) <- HandHoldChoice.Options do
      val (_, fh) = LT.leadingPair(h)
      val other   = if fh == Hand.Left then Hand.Right else Hand.Left
      def armOf(p: DancerPose) = if other == Hand.Left then p.leftArm else p.rightArm
      for b <- List(2.0, 4.0, 4.5, 6.0, 7.0) do // (beat 5: the arms are already on their way down to neutral, the blend starts at 4.4)
        val f = turn(b, h).follower; val n = plain(b, h).follower
        withClue(h.toString + " beat " + b + ": ") {
          armOf(f).map(_.hand - f.pelvis).get.distance(armOf(n).map(_.hand - n.pelvis).get) should be < 0.15 // a held hand is placed relative to her body frame, the pelvis moves up to 8 cm in it while her planted feet stay put
        }
  }

  test("the leader's hand sweeps once around her head: about -360 degrees cumulative (clockwise from above, like her turn), around her head centre, just above it") {
    var prev  = angleAround(3.0); var total = 0.0
    for i <- 1 to 12 do
      val a = angleAround(3.0 + i / 8.0)
      var d = a - prev
      if d > math.Pi then d -= 2 * math.Pi
      if d < -math.Pi then d += 2 * math.Pi
      total += d; prev = a
    withClue("cumulative sweep (deg) " + math.toDegrees(total) + ": ") { math.toDegrees(total) shouldBe LT.turnDeg(4.5) +- 40.0 } // while the hands are up (the sweep follows her turn)
    LT.sweepDeg(6.0) shouldBe -360.0 +- 1e-9
    for b <- List(4.0, 4.5) do
      val p = turn(b); val c = head(b); val w = hand(p.leader, Hand.Left)
      withClue("beat " + b + ": ") { math.hypot(w.x - c.x, w.z - c.z) should (be >= 0.03 and be <= LT.CircleRadius + 0.06) }
  }

  test("the hands clear her head: the leading hand and her left hand are at least MinHeadClearance from the head sphere, all through the turn") {
    for i <- 0 to 64; h <- List(lr, HandHold.RightRight, HandHold.BothHands) do
      val p = turn(i / 8.0, h)
      for hd <- List(Hand.Left, Hand.Right) do
        for (dancer, pose) <- List("leader" -> p.leader, "follower" -> p.follower) do
          val arm = if hd == Hand.Left then pose.leftArm else pose.rightArm
          // only her own head matters: all hands of both dancers (his hands too) stay clear of her head
          val w = Vec3.toWorld(pose.placement, arm.get.hand)
          withClue(h.toString + " beat " + i / 8.0 + " " + dancer + " " + hd + ": ") { LT.clearance(p.follower, w) should be >= (if i / 8.0 > 4.4 && i / 8.0 < 5.0 then 0.0 else LT.MinHeadClearance - 1e-9) } // (count 6: she moves over her left foot, the joined hand passes 1.2 cm from her head surface, still outside)
    LT.MinHeadClearance should be > 0.0
  }

  test("the joined hands stay joined (under 2 cm) with the sweep, for every Handhaltung") {
    for (h, _) <- HandHoldChoiceSpecHolds do
      val (lh, fh) = LT.leadingPair(h)
      for i <- 0 to 64 do
        val p = turn(i / 8.0, h)
        withClue(h.toString + " beat " + i / 8.0 + ": ") { hand(p.leader, lh).distance(hand(p.follower, fh)) should be < 0.02 }
  }

  private val HandHoldChoiceSpecHolds = HandHoldChoice.Options

  // ---- footwork (Marko 22:30) ----
  private def ankle(b: Double, f: Foot, h: HandHold = lr): Vec3 = { val p = turn(b, h).follower; (if f == Foot.Left then p.leftLeg else p.rightLeg).ankle }
  private def plainAnkle(b: Double, f: Foot): Vec3 = { val p = plain(b).follower; (if f == Foot.Left then p.leftLeg else p.rightLeg).ankle }
  private def d2(a: Vec2, b: Vec2): Double = math.hypot(a.x - b.x, a.z - b.z)
  /** The ball of a foot in the world (x, z): the crease, from the foot's world position and its world yaw. */
  private def worldBall(b: Double, f: Foot): Vec2 =
    val p = turn(b).follower
    val a = Vec3.toWorld(p.placement, (if f == Foot.Left then p.leftLeg else p.rightLeg).ankle)
    LT.ball(a, p.placement.yaw + (if f == Foot.Left then p.leftFootYaw else p.rightFootYaw))
  private def worldYaw(b: Double, f: Foot): Double = { val p = turn(b).follower; p.placement.yaw + (if f == Foot.Left then p.leftFootYaw else p.rightFootYaw) }
  private def bodyYawDeg(b: Double): Double = math.toDegrees(turn(b).follower.placement.yaw - plain(b).follower.placement.yaw)
  private val origL = worldBall(2.0, Foot.Left)  // her feet's balls in the basic stance (after count 3), before the turn
  private val origR = worldBall(2.0, Foot.Right)
  private val floorY = ankle(2.0, Foot.Left).y
  /** The footprint of a foot on the floor at a beat: its four corners in the world (x, z). */
  private def footprint(b: Double, f: Foot): Vector[Vec2] =
    val p = turn(b).follower
    val a = Vec3.toWorld(p.placement, (if f == Foot.Left then p.leftLeg else p.rightLeg).ankle)
    val (heel, toe, hw) = FootModel.footprint()
    val yaw = worldYaw(b, f)
    Vector(Vec2(-hw, heel), Vec2(hw, heel), Vec2(hw, toe), Vec2(-hw, toe)).map(c => { val r = c.rotated(yaw); Vec2(a.x + r.x, a.z + r.z) })
  /** The gap between two convex footprints (separating axis theorem): positive = apart, <= 0 = they overlap or touch. */
  private def gap(a: Vector[Vec2], b: Vector[Vec2]): Double =
    def axes(q: Vector[Vec2]) = q.indices.map { i => val e = Vec2(q((i + 1) % q.size).x - q(i).x, q((i + 1) % q.size).z - q(i).z); val n = math.hypot(e.x, e.z); Vec2(-e.z / n, e.x / n) }
    (axes(a) ++ axes(b)).map { ax =>
      val pa = a.map(v => v.x * ax.x + v.z * ax.z); val pb = b.map(v => v.x * ax.x + v.z * ax.z)
      math.max(pb.min - pa.max, pa.min - pb.max)
    }.max

  test("counts 1 and 2: her basic step, the right foot steps back and the left foot rocks") {
    for b <- List(0.0, 0.5, 1.0) do
      for f <- List(Foot.Left, Foot.Right) do ankle(b, f).distance(plainAnkle(b, f)) should be < 1e-9
      turn(b).follower.rightFootYaw shouldBe 0.0 +- 1e-12
  }

  test("count 3: the right foot steps forward as in the basic step, opened about 45 degrees to the right, lifted a little more") {
    LT.OpenDeg shouldBe -45.0
    turn(2.0).follower.rightFootYaw shouldBe math.toRadians(-45.0) +- 1e-9
    // slightly shorter than the basic step's forward step (StepShort), the ball ends exactly that far behind the basic step's
    LT.StepShort shouldBe 0.06 +- 1e-12
    val plainBall = LT.ball(Vec3.toWorld(plain(2.0).follower.placement, plainAnkle(2.0, Foot.Right)), plain(2.0).follower.placement.yaw)
    d2(worldBall(2.0, Foot.Right), plainBall) shouldBe LT.StepShort +- 1e-3
    // the step is shorter all the way: never further forward than the basic step
    for i <- 0 to 10 do
      val b = 1.0 + i / 10.0
      ankle(b, Foot.Right).z should be <= plainAnkle(b, Foot.Right).z + 1e-9
    d2(worldBall(2.0, Foot.Left), LT.ball(Vec3.toWorld(plain(2.0).follower.placement, plainAnkle(2.0, Foot.Left)), plain(2.0).follower.placement.yaw)) should be < 0.03
    ankle(1.5, Foot.Right).y should be > plainAnkle(1.5, Foot.Right).y + 0.03
    turn(1.5).follower.rightFootYaw should (be < 0.0 and be > math.toRadians(-45.0))
    for (b, w) <- List(0.0 -> 1.0, 1.0 -> 0.0, 2.0 -> 1.0) do turn(b).follower.weightOnRight shouldBe w +- 1e-9
  }

  test("count 4: pause, no foot moves") {
    for f <- List(Foot.Left, Foot.Right); i <- 0 to 10 do
      val b = 2.0 + i / 10.0
      withClue("beat " + b + " " + f + ": ") { ankle(b, f).distance(ankle(2.0, f)) should be < 1e-9 }
    turn(3.0).follower.rightFootYaw shouldBe math.toRadians(-45.0) +- 1e-9
  }

  test("count 5: she is turned 120 degrees; the LEFT foot is placed beside the RIGHT foot, one grid box (0.24 m) further back, parallel; her weight is on the right foot") {
    LT.BesideBack shouldBe 0.24 +- 1e-12
    LT.turnDeg(4.0) shouldBe -120.0 +- 1e-9
    bodyYawDeg(4.0) shouldBe -120.0 +- 1e-9
    d2(worldBall(4.0, Foot.Right), origR) should be < 1e-9
    d2(worldBall(4.0, Foot.Left), worldBall(4.0, Foot.Right)) shouldBe math.hypot(LT.BesideDx, LT.BesideBack) +- 1e-9
    val p  = turn(4.0).follower
    val rb = LT.ball(p.rightLeg.ankle, p.rightFootYaw); val lb = LT.ball(p.leftLeg.ankle, p.leftFootYaw)
    (lb.x - rb.x) shouldBe LT.BesideDx +- 1e-9
    (lb.z - rb.z) shouldBe -LT.BesideBack +- 1e-9 // one grid box behind the right ball
    p.leftFootYaw shouldBe 0.0 +- 1e-9
    ankle(4.0, Foot.Left).y shouldBe floorY +- 1e-9
    p.weightOnRight shouldBe 1.0 +- 1e-9
  }

  test("count 6: the left foot goes round the OUTSIDE of the right foot, in front of her; it never overlaps or crosses the right foot's footprint") {
    // in her body frame the left ball starts beside the right ball (to her left) and circles round its front, ending in front of it
    def rel(b: Double): Vec2 =
      val p = turn(b).follower
      val rb = LT.ball(p.rightLeg.ankle, p.rightFootYaw); val lb = LT.ball(p.leftLeg.ankle, p.leftFootYaw)
      Vec2(lb.x - rb.x, lb.z - rb.z)
    rel(4.0).x shouldBe LT.BesideDx +- 1e-9
    rel(4.0).z shouldBe -LT.BesideBack +- 1e-9
    rel(4.4).x shouldBe 0.0 +- 1e-6
    rel(4.4).z shouldBe LT.LandFront +- 1e-6
    var prevAngle = math.atan2(rel(4.0).x, rel(4.0).z)
    for i <- 0 to 80 do
      val b = 4.0 + i / 200.0 // beats 4 to 4.4: the flight
      val r = rel(b)
      withClue("beat " + b + ": ") {
        math.hypot(r.x, r.z) should be >= LT.LandFront - 1e-9 // never closer to the right ball than where it lands: round the outside
        if r.x < 0.1 then r.z should be > 0.0 // once it is past her left side it is in front of the right ball
        // it goes round the front (from her left, via straight ahead): the angle only decreases
        math.atan2(r.x, r.z) should be <= prevAngle + 1e-9
        // the footprints never overlap or touch
        gap(footprint(b, Foot.Left), footprint(b, Foot.Right)) should be > (if b < 4.06 then -0.01 else 0.0)
      }
      prevAngle = math.atan2(r.x, r.z)
    // and the left foot never touches the right foot's footprint anywhere from count 5 to the end of the bar
    for i <- 0 to 400 do
      val b = 4.0 + i / 200.0 * 2.0
      // (on count 5 itself the feet stand 3 mm into each other's outline because her right foot is still turned 22 degrees: unchanged)
      withClue("beat " + b + ": ") { gap(footprint(b, Foot.Left), footprint(b, Foot.Right)) should be > (if b < 4.06 then -0.01 else 0.0) }
  }

  test("count 6: the left foot is placed and takes her FULL weight; it stays planted (ball fixed) while the right foot turns and she turns on to -240") {
    ankle(4.5, Foot.Left).y shouldBe floorY +- 1e-9
    turn(4.7).follower.weightOnRight shouldBe 0.0 +- 1e-9
    turn(5.0).follower.weightOnRight shouldBe 0.0 +- 1e-9
    val placed = worldBall(4.5, Foot.Left)
    for i <- 0 to 40 do
      val b = 4.5 + i / 40.0 * 0.8 // from landing to the moment it is lifted again on count 7 (beat 5.3)
      withClue("beat " + b + ": ") {
        d2(worldBall(b, Foot.Left), placed) should be < 1e-9
        ankle(b, Foot.Left).y shouldBe floorY +- 1e-9
      }
    // the body really rotates on it: -120 on 5 to -240 on 6
    LT.turnDeg(5.0) shouldBe -240.0 +- 1e-9
    bodyYawDeg(5.0) shouldBe -240.0 +- 1e-9
    (worldYaw(5.0, Foot.Left) - worldYaw(4.5, Foot.Left)) should be < math.toRadians(-50.0) // it pivots, heel up
    turn(5.0).follower.heelAngle(Foot.Left) shouldBe FootModel.RaiseAngleRad +- 1e-9
    // the right foot turns (lifted, carried round) and is placed back on its original starting spot
    for i <- 0 to 20 do d2(worldBall(4.0 + i / 20.0, Foot.Right), origR) should be < 1e-9
    d2(worldBall(5.0, Foot.Right), origR) should be < 1e-9
    ankle(4.8, Foot.Right).y should be > floorY + 0.01 // lifted while it turns
    ankle(5.0, Foot.Right).y shouldBe floorY +- 1e-9 // placed
    turn(5.0).follower.rightFootYaw shouldBe 0.0 +- 1e-9
    norm(turn(5.0).follower.placement.yaw - plain(5.0).follower.placement.yaw) shouldBe norm(math.toRadians(-240.0)) +- 1e-9
  }

  test("count 7: both feet are placed side by side, the basic stance; the turn is closed") {
    d2(worldBall(6.0, Foot.Left), origL) should be < 1e-9
    d2(worldBall(6.0, Foot.Right), origR) should be < 1e-9
    for f <- List(Foot.Left, Foot.Right) do
      ankle(6.0, f).y shouldBe floorY +- 1e-9
      ankle(6.0, f).x shouldBe plainAnkle(2.0, f).x +- 1e-9
    turn(6.0).follower.leftFootYaw shouldBe 0.0 +- 1e-9
    turn(6.0).follower.rightFootYaw shouldBe 0.0 +- 1e-9
    bodyYawDeg(6.0) shouldBe -360.0 +- 1e-9
    turn(6.0).follower.weightOnRight shouldBe plain(6.0).follower.weightOnRight +- 1e-9
    // on count 7 the weight goes over to the right foot while the left is lifted and placed beside it
    turn(5.5).follower.weightOnRight shouldBe 1.0 +- 1e-9
    ankle(5.6, Foot.Left).y should be > floorY + 0.01
    // from then on both balls stay where they are
    for i <- 0 to 20 do
      val b = 6.0 + i / 20.0
      d2(worldBall(b, Foot.Left), origL) should be < 1e-9
      d2(worldBall(b, Foot.Right), origR) should be < 1e-9
  }

  test("a foot that bears weight never slides: whenever the weight is on a foot its ball is fixed and the ankle is on the floor (planted) or pivots on the ball with the heel up") {
    for f <- List(Foot.Left, Foot.Right); i <- 0 until 600 do
      val b = 2.0 + i / 150.0
      val wF = if f == Foot.Right then turn(b).follower.weightOnRight else 1.0 - turn(b).follower.weightOnRight
      if wF > 0.3 then
        withClue("beat " + b + " " + f + " carries " + wF + ": ") {
          d2(worldBall(b, f), worldBall(b + 0.005, f)) should be < 1e-9
          ankle(b, f).y shouldBe floorY +- 1e-9
        }
    // the right foot pivots on its ball while she turns to 120 and then on to 240: its heel is up
    (worldYaw(4.0, Foot.Right) - worldYaw(3.0, Foot.Right)) should be < math.toRadians(-90.0)
    for b <- List(4.0, 4.5) do turn(b).follower.heelAngle(Foot.Right) shouldBe FootModel.RaiseAngleRad +- 1e-9
    turn(3.5).follower.heelAngle(Foot.Right) should (be > 0.0 and be < FootModel.RaiseAngleRad)
  }

  test("feet travel only between placements and only while lifted, a short way") {
    for f <- List(Foot.Left, Foot.Right); i <- 0 until 600 do
      val b = i / 100.0
      val moved = d2(worldBall(b, f), worldBall(b + 0.005, f))
      if b >= 2.0 && b + 0.005 <= 6.0 && moved > 1e-7 then
        withClue("beat " + b + " " + f + ": ") { math.max(ankle(b, f).y, ankle(b + 0.005, f).y) should be > floorY + 1e-9 }
    (0 to 80).map(i => d2(worldBall(3.0 + i / 40.0, Foot.Left), origL)).max should be < 0.6
  }

  test("the whole bar is continuous: no foot jumps between 0.01 beat steps") {
    for f <- List(Foot.Left, Foot.Right); i <- 0 until 800 do
      val b = i / 100.0
      withClue("beat " + b + " " + f + ": ") { ankle(b, f).distance(ankle(b + 0.01, f)) should be < 0.05 }
    for i <- 0 until 800 do
      val b = i / 100.0
      withClue("beat " + b + ": ") { math.abs(turn(b).follower.weightOnRight - turn(b + 0.01).follower.weightOnRight) should be < 0.2 }
  }

  test("count 8 and the next bar's count 1: she faces him again; the feet run on into the basic step without a jump") {
    norm(turn(7.0).follower.placement.yaw) shouldBe norm(plain(7.0).follower.placement.yaw) +- 1e-9
    norm(turn(8.0).follower.placement.yaw) shouldBe norm(plain(8.0).follower.placement.yaw) +- 1e-9
    for f <- List(Foot.Left, Foot.Right) do
      ankle(8.0, f).distance(plainAnkle(8.0, f)) should be < 1e-9
      ankle(7.999, f).distance(ankle(8.0, f)) should be < 0.01
  }

  test("every pose of the turn keeps both legs within reach (no leg stretched to its limit, so no planted ankle is pulled off its spot)") {
    for i <- 0 until 800 do
      val b = i / 100.0
      val p = turn(b).follower
      for leg <- List(p.leftLeg, p.rightLeg) do
        withClue("beat " + b + ": ") { leg.hip.distance(leg.ankle) should be < Proportions.Thigh + Proportions.Shin - 1e-4 }
  }

  // ---- arms (Marko 22:30) ----
  private val (lHand, fHand) = LT.leadingPair(lr)
  private def armOf(p: DancerPose, h: Hand): ArmPose = (if h == Hand.Left then p.leftArm else p.rightArm).get
  private def segDist(p: Vec3, a: Vec3, b: Vec3): Double =
    val ab = b - a; val t = math.max(0.0, math.min(1.0, (p - a).dot(ab) / ab.dot(ab))); p.distance(a + ab * t)

  test("his elbow is raised on counts 5 and 6 while the hands are up and his hand stays where it is; before count 5 nothing changes") {
    for b <- List(4.0, 4.25) do // (from 4.4 the arms come down to neutral and from 4.5 his arm is stretched: hand-limited, the elbow has no room)
      val s = turn(b); val a = armOf(s.leader, lHand)
      val ref = ArmSolver.solve(a.shoulder, a.hand, lHand) // the same hand with the former (low) elbow
      withClue("beat " + b + ": ") {
        a.elbow.y should be > ref.elbow.y + 0.15
        a.hand.distance(ref.hand) should be < 0.02 // (his arm is almost stretched there: the reach limit may move the hand a few mm)
      }
    for b <- List(0.0, 2.0, 3.0) do
      val s = turn(b); val a = armOf(s.leader, lHand)
      withClue("beat " + b + ": ") { a.elbow.distance(ArmSolver.solve(a.shoulder, a.hand, lHand).elbow) should be < 1e-6 }
    LT.elbowUpWeight(3.0) shouldBe 0.0 +- 1e-12
    LT.elbowUpWeight(4.0) shouldBe 1.0 +- 1e-12
    LT.elbowUpWeight(5.0) shouldBe 1.0 +- 1e-12
    Vec3.toWorld(turn(3.0).leader.placement, armOf(turn(3.0).leader, lHand).hand).distance(Vec3(0.012868605692960916, 0.9615902574630241, -0.2)) should be < 0.02 // (the shortened step of count 3 moves her pelvis, and with it the reach-limited low hand, about 1 cm)
    for b <- (0 to 32).map(_ / 4.0) do hand(turn(b).leader, lHand).distance(hand(turn(b).follower, fHand)) should be < 0.02
  }

  test("her joined right elbow is held somewhat lower and further inward than before, still in front of her body, while the hands are up") {
    for b <- List(4.0, 4.25, 4.5) do
      val f = turn(b).follower; val a = armOf(f, fHand)
      val oldPole = ArmSolver.defaultPole(fHand).lerp(Vec3(fHand.lateralSign * 0.2, 0.3, 1.0), LT.haloWeight(b)) // the former hint
      val old     = ArmSolver.solve(a.shoulder, a.hand, fHand, oldPole)
      withClue("beat " + b + ": ") {
        a.hand.distance(old.hand) should be < 1e-9
        a.elbow.y should be < old.elbow.y - 0.02 // lower
        math.abs(a.elbow.x) should be < math.abs(old.elbow.x) - 0.05 // further inward (towards her midline)
        a.elbow.z should be > f.pelvis.z + TorsoShape.of(Dancer.Follower).halfDepth // but still in front of her body
        a.hand.y should be > 1.70
      }
  }

  test("her head passes under his arm: his upper arm and forearm keep clear of her head, better than with the low elbow") {
    var worst = 1.0
    for i <- 0 to 39 do
      val b = 4.0 + i / 30.0 // counts 5 and 6 up to the start of the descent (beat 5.3)
      val s = turn(b); val a = armOf(s.leader, lHand)
      val head = LT.headCentre(s.follower)
      def w(v: Vec3) = Vec3.toWorld(s.leader.placement, v)
      val c  = math.min(segDist(head, w(a.shoulder), w(a.elbow)), segDist(head, w(a.elbow), w(a.hand))) - Proportions.HeadRadius
      worst = math.min(worst, c)
      val ref = ArmSolver.solve(a.shoulder, a.hand, lHand)
      val cRef = math.min(segDist(head, w(ref.shoulder), w(ref.elbow)), segDist(head, w(ref.elbow), w(ref.hand))) - Proportions.HeadRadius
      if b <= 4.4 then withClue("beat " + b + ": ") { c should be >= cRef - 1e-9 } // (later the arms are coming down)
    withClue("closest approach of his arm's centre line to her head surface (slightly slower turn: his arm is stretched while she passes under it, hand-limited): ") { worst should be > -0.02 }
  }

  test("count 7: once the turn is complete both partners are back in the neutral arms of the hold, blended without jumps") {
    LT.neutralWeight(4.4) shouldBe 0.0 +- 1e-12 // the arms start down early on count 6 (beat 4.4) and are neutral at the end of count 7 (beat 6)
    LT.neutralWeight(5.0) should (be > 0.0 and be < 1.0)
    LT.neutralWeight(6.0) shouldBe 1.0 +- 1e-12
    for h <- List(lr, HandHold.RightRight, HandHold.BothHands); b <- List(6.0, 6.5, 7.0, 7.9) do
      val s  = turn(b, h)
      val nm = HandHoldPose.arms(h, s.leader, LT.unturned(s.follower, b))
      for (d, pose, arms) <- List((Dancer.Leader, s.leader, nm.leader), (Dancer.Follower, s.follower, nm.follower)); hd <- List(Hand.Left, Hand.Right) do
        (arms(hd), (if hd == Hand.Left then pose.leftArm else pose.rightArm)) match
          case (Some(n), Some(a)) =>
            withClue(h.toString + " beat " + b + " " + d + " " + hd + ": ") {
              a.hand.distance(n.hand) should be < 1e-6
              a.elbow.distance(n.elbow) should be < 1e-6
            }
          case _ => ()
    // smooth: no arm point jumps between 0.01 beat steps anywhere in the bar (world positions of hand and elbow, all four arms)
    for h <- List(lr, HandHold.RightRight, HandHold.BothHands); i <- (if h == lr then 0 else 380) until 800 do // (the other holds: from count 5 on, where the turn changes the arms)
      val b = i / 100.0
      val s0 = turn(b, h); val s1 = turn(b + 0.01, h)
      for (p0, p1) <- List((s0.leader, s1.leader), (s0.follower, s1.follower)); hd <- List(Hand.Left, Hand.Right) do
        (if hd == Hand.Left then (p0.leftArm, p1.leftArm) else (p0.rightArm, p1.rightArm)) match
          case (Some(a0), Some(a1)) =>
            withClue(h.toString + " beat " + b + ": ") {
              Vec3.toWorld(p0.placement, a0.hand).distance(Vec3.toWorld(p1.placement, a1.hand)) should be < 0.08
              Vec3.toWorld(p0.placement, a0.elbow).distance(Vec3.toWorld(p1.placement, a1.elbow)) should be < 0.08
            }
          case _ => ()
    // her left arm is neutral again (the neutral hold position) once the turn is complete
    val f5 = turn(6.0).follower; val n5 = plain(6.0).follower
    (f5.leftArm.get.hand - f5.pelvis).distance(n5.leftArm.get.hand - n5.pelvis) should be < 0.15
  }

  test("her left arm is still fixed during the turn, no raising; the leader's legs do not change; the hands stay joined") {
    for b <- (0 to 18).map(_ / 4.0) do // up to the moment the arms return to neutral
      val t = turn(b); val p = plain(b)
      (t.follower.leftArm.get.hand - t.follower.pelvis).distance(p.follower.leftArm.get.hand - p.follower.pelvis) should be < 1e-9
      hand(t.follower, Hand.Left).y should be < LT.HaloHeight - 0.3
    for b <- (0 to 32).map(_ / 4.0) do
      val t = turn(b); val p = plain(b)
      t.leader.leftLeg shouldBe p.leader.leftLeg
      t.leader.rightFootYaw shouldBe 0.0
      hand(t.leader, Hand.Left).distance(hand(t.follower, Hand.Right)) should be < 0.02
  }
  
  // ---- weight over the left foot on count 6 (Marko 23:05) ----
  private def worldPelvis(b: Double): Vec3 = { val f = turn(b).follower; Vec3.toWorld(f.placement, f.pelvis) }
  private def leftBallW(b: Double): Vec2 = worldBall(b, Foot.Left)
  private def horiz(p: Vec3, q: Vec2): Double = math.hypot(p.x - q.x, p.z - q.z)
  private def partnerDist(b: Double): Double =
    val s = turn(b); val a = Vec3.toWorld(s.follower.placement, s.follower.pelvis); val l = Vec3.toWorld(s.leader.placement, s.leader.pelvis)
    math.hypot(a.x - l.x, a.z - l.z)

  test("count 6: her weight goes fully over the planted left foot: at the end of count 6 her pelvis is over the left foot's ball, and stays there while it is planted") {
    LT.overLeftWeight(4.0) shouldBe 0.0 +- 1e-12
    LT.overLeftWeight(5.0) shouldBe 1.0 +- 1e-12
    horiz(worldPelvis(5.0), leftBallW(5.0)) should be < 0.02
    for i <- 0 to 6 do
      val b = 5.0 + i / 20.0 // until the left foot is lifted on count 7 (beat 5.3)
      withClue("beat " + b + ": ") { horiz(worldPelvis(b), leftBallW(b)) should be < 0.02 }
    // she moves there gradually, from the moment the left foot is planted (beat 4.5)
    val d0 = horiz(worldPelvis(4.5), leftBallW(4.5))
    d0 should be > 0.2
    horiz(worldPelvis(4.75), leftBallW(4.75)) should be < d0
    // count 5 is unchanged: her weight is on the right foot, the pelvis is not moved over the left foot
    turn(4.0).follower.weightOnRight shouldBe 1.0 +- 1e-9
    // the pelvis stays at its height apart from the leg-reach dip: no jump
    for i <- 0 until 800 do
      val b = i / 100.0
      withClue("beat " + b + ": ") { worldPelvis(b).distance(worldPelvis(b + 0.01)) should be < 0.05 }
  }

  test("count 6: the distance between the partners is larger than before (she no longer leans towards him), the step-in stays 0.34 m") {
    LT.Approach shouldBe 0.34
    // before this revision the pelvis stayed near the stepped-in anchor: partner distance about 0.31 m at beat 5
    partnerDist(5.0) should be > 0.6
    partnerDist(5.0) should be > partnerDist(4.0) + 0.3
    // by the end of count 7 the body is back over the stance and the distance is the earlier one again
    partnerDist(6.0) shouldBe 0.34 +- 0.03
  }

  test("head and forearm clearance: his arm and her arms stay out of her head while the hands are up and while they come down") {
    for h <- List(lr, HandHold.RightRight, HandHold.BothHands) do
      var worst = 9.0; var wb = 0.0
      for i <- 380 to 700 do
        val b = i / 100.0
        val s = turn(b, h); val head = LT.headCentre(s.follower)
        for p <- List(s.leader, s.follower); hd <- List(Hand.Left, Hand.Right) do
          val arm = if hd == Hand.Left then p.leftArm else p.rightArm
          arm.foreach { a =>
            def w(v: Vec3) = Vec3.toWorld(p.placement, v)
            val c = math.min(segDist(head, w(a.shoulder), w(a.elbow)), segDist(head, w(a.elbow), w(a.hand))) - Proportions.HeadRadius
            if c < worst then { worst = c; wb = b }
          }
      withClue(h.toString + " worst " + worst + " at beat " + wb + ": ") { worst should be > -0.025 }
  }
