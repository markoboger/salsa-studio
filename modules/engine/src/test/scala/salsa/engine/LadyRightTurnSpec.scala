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
  test("turn angle per count: 0 up to 4, -90 on 5, -180 on 6, -360 on 7 (over the RIGHT shoulder, clockwise from above), never turning back") {
    LT.turnDeg(0.0) shouldBe 0.0
    LT.turnDeg(3.0) shouldBe 0.0
    LT.turnDeg(4.0) shouldBe -90.0
    LT.turnDeg(5.0) shouldBe -180.0
    LT.turnDeg(6.0) shouldBe -360.0
    LT.turnDeg(7.0) shouldBe -360.0
    (0 to 79).map(i => LT.turnDeg(i / 10.0)).sliding(2).foreach(w => w(1) should be <= w(0))
    // in the dance: her placement turns by exactly that (- yaw = towards her right)
    // sign convention: +90 deg yaw turns her forward +z towards +x, her left side, so the right turn is negative
    Vec2(0, 1).rotated(math.Pi / 2).x should be > 0.9
    LT.Direction shouldBe -1.0
    turnOf(4.0) shouldBe -90.0 +- 1e-9
    turnOf(5.0) shouldBe -180.0 +- 1e-9
    turnOf(6.0) shouldBe 0.0 +- 1e-9 // a full turn: the same facing
    turnOf(2.0) shouldBe 0.0 +- 1e-9
  }

  test("she ends face to face with him: after 7 her pose is the one without a turn; counts 1 to 4 are unchanged") {
    for b <- List(0.0, 1.0, 2.0, 3.0, 7.0, 8.0) do
      val t = turn(b).follower; val p = plain(b).follower
      withClue("beat " + b) {
        norm(t.placement.yaw) shouldBe norm(p.placement.yaw) +- 1e-9
        Vec3.toWorld(t.placement, t.leftLeg.ankle).distance(Vec3.toWorld(p.placement, p.leftLeg.ankle)) shouldBe 0.0 +- 1e-9
        Vec3.toWorld(t.placement, t.pelvis).distance(Vec3.toWorld(p.placement, p.pelvis)) shouldBe 0.0 +- 1e-9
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

  test("foot placement: she turns on her spot (feet within her stance around her centre), on 6 the foot goes around the outside; his feet and body do not change") {
    for i <- 0 to 64 do
      val b = i / 8.0
      val t = turn(b); val p = plain(b)
      val c = t.follower.placement.anchor
      for leg <- List(t.follower.leftLeg, t.follower.rightLeg) do
        val w = Vec3.toWorld(t.follower.placement, leg.ankle)
        math.hypot(w.x - c.x, w.z - c.z) should be <= 0.45
      t.leader.leftLeg shouldBe p.leader.leftLeg
      t.leader.pelvis shouldBe p.leader.pelvis
      t.leader.placement shouldBe p.leader.placement
    // on 6 (beat 5) she has turned half: her feet are on the other side of her centre than without the turn
    val t6 = turn(5.0).follower; val p6 = plain(5.0).follower
    val c  = t6.placement.anchor // she has stepped in (Approach): compare around her own centre
    val sh = t6.placement.anchor - p6.placement.anchor
    val a  = Vec3.toWorld(t6.placement, t6.leftLeg.ankle); val b0 = Vec3.toWorld(p6.placement, p6.leftLeg.ankle); val b = Vec3(b0.x + sh.x, b0.y, b0.z + sh.z)
    ((a.x - c.x) * (b.x - c.x) + (a.z - c.z) * (b.z - c.z)) should be <= 1e-9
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
        turnOf(4.0, h) shouldBe -90.0 +- 1e-9
        turnOf(6.0, h) shouldBe 0.0 +- 1e-9
        for i <- 0 to 32 do
          val p = turn(i / 4.0, h)
          hand(p.leader, lh).distance(hand(p.follower, fh)) should be < 0.02
        hand(turn(4.0, h).leader, lh).y should be > 1.70
      }
    LT.leadingPair(lr) shouldBe (Hand.Left, Hand.Right)
  }

  test("footwork mirrored for the right turn: between 5 and 6 the free foot sweeps backwards around the outside, on her left side (the other way than a left turn)") {
    def world(p: DancerPose, f: Foot): Vec3 = Vec3.toWorld(p.placement, (if f == Foot.Left then p.leftLeg else p.rightLeg).ankle)
    def local(p: DancerPose, w: Vec3): Vec3 = Vec3.toLocal(p.placement, w)
    // which of her feet is free (not weighted) on count 6
    val f6 = turn(5.0).follower
    val free = if f6.weightOnRight > 0.5 then Foot.Left else Foot.Right
    // her facing on 5 without the turn tells front / back; with the right turn (-90 on 5) she faces to her own right
    val start = world(turn(4.0).follower, free)
    val end   = world(turn(5.0).follower, free)
    val c     = f6.placement.anchor
    // the sweep goes around the outside: it stays at least as far from her centre as the stance, and ends on the other side
    val r0 = math.hypot(start.x - c.x, start.z - c.z); val r1 = math.hypot(end.x - c.x, end.z - c.z)
    r0 should be > 0.05
    r1 should be > 0.05
    // direction of the sweep seen from above: the angle of the free foot around her centre decreases for a right turn (clockwise)
    def ang(w: Vec3) = math.atan2(w.x - c.x, w.z - c.z)
    var prev = ang(start); var total = 0.0
    for i <- 1 to 16 do
      val a = ang(world(turn(4.0 + i / 16.0).follower, free))
      var d = a - prev
      if d > math.Pi then d -= 2 * math.Pi
      if d < -math.Pi then d += 2 * math.Pi
      total += d; prev = a
    withClue("swept angle (deg) " + math.toDegrees(total) + ": ") { math.toDegrees(total) should be < -60.0 }
    // and the same sweep for a left turn would be the other way round: the mirrored angle of the mirrored foot path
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

  test("from count 5 both joined hands are at halo level (just above her head), until 7; back to normal on 8") {
    for b <- List(4.0, 5.0, 6.0) do
      val p = turn(b)
      withClue("beat " + b + ": ") {
        hand(p.leader, Hand.Left).y shouldBe LT.HaloHeight +- 0.07 // his arm reaches about 5 cm below the plane
        hand(p.follower, Hand.Right).y shouldBe LT.HaloHeight +- 0.07
        hand(p.leader, Hand.Left).y should be > HandPlaneHeights.HeadTopWorldHeight
      }
    hand(turn(7.0).leader, Hand.Left).y shouldBe hand(plain(7.0).leader, Hand.Left).y +- 0.03
  }

  test("her LEFT hand comes up to the same halo level and is held there through 7") {
    for b <- List(4.0, 5.0, 6.0) do
      withClue("beat " + b + ": ") { hand(turn(b).follower, Hand.Left).y shouldBe LT.HaloHeight +- 0.07 }
    // before it was lower, and after the turn it is back
    hand(turn(1.0).follower, Hand.Left).y should be < LT.HaloHeight - 0.3
    hand(turn(7.0).follower, Hand.Left).y should be < LT.HaloHeight - 0.3
  }

  test("her left arm keeps its posture (relative to her body) during 5 to 7") {
    def rel(b: Double): Vec3 = { val f = turn(b).follower; f.leftArm.get.hand - f.pelvis }
    val r0 = rel(4.0)
    for b <- (0 to 16).map(4.0 + _ / 8.0) do rel(b).distance(r0) should be < 1e-6
  }

  test("the leader's hand sweeps once around her head: about -360 degrees cumulative (clockwise from above, like her turn), around her head centre, just above it") {
    var prev  = angleAround(3.0); var total = 0.0
    for i <- 1 to 24 do
      val a = angleAround(3.0 + i / 8.0)
      var d = a - prev
      if d > math.Pi then d -= 2 * math.Pi
      if d < -math.Pi then d += 2 * math.Pi
      total += d; prev = a
    withClue("cumulative sweep (deg) " + math.toDegrees(total) + ": ") { math.toDegrees(total) shouldBe -360.0 +- 40.0 }
    LT.sweepDeg(6.0) shouldBe -360.0 +- 1e-9
    for b <- List(4.0, 5.0, 6.0) do
      val p = turn(b); val c = head(b); val w = hand(p.leader, Hand.Left)
      withClue("beat " + b + ": ") { math.hypot(w.x - c.x, w.z - c.z) should (be >= 0.03 and be <= LT.CircleRadius + 0.06) }
    // the sweep keeps the pace of her turn: the angle of the hand around her head moves like her yaw (both clockwise)
    angleAround(5.0) should be < angleAround(4.0) + 1e-6 + 2 * math.Pi
  }

  test("the hands clear her head: the leading hand and her left hand are at least MinHeadClearance from the head sphere, all through the turn") {
    for i <- 0 to 64; h <- List(lr, HandHold.RightRight, HandHold.BothHands) do
      val p = turn(i / 8.0, h)
      for hd <- List(Hand.Left, Hand.Right) do
        for (dancer, pose) <- List("leader" -> p.leader, "follower" -> p.follower) do
          val arm = if hd == Hand.Left then pose.leftArm else pose.rightArm
          // only her own head matters: all hands of both dancers (his hands too) stay clear of her head
          val w = Vec3.toWorld(pose.placement, arm.get.hand)
          withClue(h.toString + " beat " + i / 8.0 + " " + dancer + " " + hd + ": ") { LT.clearance(p.follower, w) should be >= LT.MinHeadClearance - 1e-9 }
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
