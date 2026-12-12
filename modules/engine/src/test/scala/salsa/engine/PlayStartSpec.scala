package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** Play keeps the displayed static pose as the start pose and dances the BasicStep from it. */
class PlayStartSpec extends AnyFunSuite with Matchers:
  private val cell    = Timeline.CellSize
  private val heels   = CoupleHeels(FootHeels(HeelState.Raised, HeelState.Flat), FootHeels(HeelState.Flat, HeelState.Raised))
  private val planeSets = List(
    HandPlanes.Auto,
    HandPlanes(Some(HandPlane.Chest), Some(HandPlane.NeckShoulder)),
    HandPlanes(Some(HandPlane.Hip), None)
  )
  private val positions = List(Position.Closed, Position.HalfOpen, Position.Open, Position.Cuddle)

  private def player(p: Position, planes: HandPlanes = HandPlanes.Auto, h: CoupleHeels = CoupleHeels.Flat, timing: Timing = Timing.On1) =
    PlayStart.player(BasicStep.figure(Position.Closed), timing, p, planes, h).fold(e => fail(e.toString), identity)

  private def ankle(d: DancerPose, f: Foot): Vec3 =
    Vec3.toWorld(d.placement, (if f == Foot.Left then d.leftLeg else d.rightLeg).ankle)

  test("the first frame (beat -1) equals the static pose: Closed, HalfOpen, Open, Cuddle, with plane overrides and raised heels") {
    for p <- positions; planes <- planeSets; h <- List(CoupleHeels.Flat, heels) do
      val scene = StaticPose.of(p, planes, h)
      val first = player(p, planes, h).poseAt(-1.0)
      withClue(p.toString + " " + planes + " " + h) {
        first.leader shouldBe scene.leader
        first.follower shouldBe scene.follower
      }
  }

  test("the hand planes of the static view are the planes of every frame (dropdown overrides carry over)") {
    val planes = HandPlanes(Some(HandPlane.Chest), Some(HandPlane.NeckShoulder))
    for p <- positions do
      val t = player(p, planes).timeline
      val expected = HandPlanes(
        planes.left.orElse(p.defaultPlanes.left), planes.right.orElse(p.defaultPlanes.right))
      t.frames.map(_.holds.planes).toSet shouldBe Set(expected)
      t.frames.map(_.position).toSet shouldBe Set(p)
  }

  test("anchors and yaw stay those of the displayed position through the whole dance") {
    for p <- positions do
      val t = player(p).timeline
      for f <- t.frames; d <- Dancer.values do f.dancer(d).placement shouldBe p.placement(d)
  }

  // ---- heel timing (Marko, 18:40/18:41): rise in the second half of a forward or backward step by the other foot, hold,
  // ---- lower in the second half of the return step. BasicStep, On1: two heel windows per 8-count and dancer.
  private def ease(u: Double): Double = { val c = math.max(0.0, math.min(1.0, u)); c * c * (3 - 2 * c) }

  /** The heel angle in degrees of the foot that is up in a window, by the beat (On1, shifted by shift beats for On2): up in
    * the second half of the step that lands on beat 0 (and 4), held, down in the second half of the return step that lands
    * on beat 2 (and 6).
    */
  private def profile(b: Double, shift: Double = 0.0): (Double, Double) = // (first window foot angle, second window foot angle)
    val w = (((b - shift) % 8) + 8) % 8
    def window(start: Double): Double =
      val x = w - start // 0: the step before the landing starts
      if x > 3.5 then 22.0 * ease((x - 3.5) / 0.5)      // not used
      else 0.0
    // first window: rise (7.5, 8], hold [0, 1.5], fall (1.5, 2]; second: rise (3.5, 4], hold [4, 5.5], fall (5.5, 6]
    val first =
      if w > 7.5 then 22.0 * ease((w - 7.5) / 0.5)
      else if w <= 1.5 then 22.0
      else if w <= 2.0 then 22.0 * (1 - ease((w - 1.5) / 0.5))
      // pauses (Marko, 19:41): the free foot (this one on count 4) rises again in the second half of count 3 -> 4, stays up
      // through the pause and the first half after it, and comes down in the second half of count 4 -> 5
      else if w <= 2.5 then 0.0
      else if w <= 3.0 then 22.0 * ease((w - 2.5) / 0.5)
      else if w <= 3.5 then 22.0
      else if w <= 4.0 then 22.0 * (1 - ease((w - 3.5) / 0.5))
      else 0.0
    val second =
      if w > 3.5 && w <= 4.0 then 22.0 * ease((w - 3.5) / 0.5)
      else if w > 4.0 && w <= 5.5 then 22.0
      else if w > 5.5 && w <= 6.0 then 22.0 * (1 - ease((w - 5.5) / 0.5))
      // pauses (Marko, 19:41): the free foot (this one on count 8) rises again in the second half of count 7 -> 8, stays up
      // through the pause and the first half after it, and comes down in the second half of count 8 -> 1
      else if w <= 6.5 then 0.0
      else if w <= 7.0 then 22.0 * ease((w - 6.5) / 0.5)
      else if w <= 7.5 then 22.0
      else 22.0 * (1 - ease((w - 7.5) / 0.5))
    (first, second)

  /** Which foot is up in the first / second window: the leader's R then L; the follower's L then R (face to face, her R steps
    * back / forward; in Cuddle she steps parallel: same feet).
    */
  private def windowFeet(d: Dancer): (Foot, Foot) = if d == Dancer.Leader then (Foot.Right, Foot.Left) else (Foot.Left, Foot.Right)

  private def angleDeg(pose: DancerPose, f: Foot): Double = math.toDegrees(pose.heelAngle(f))

  private val sampleBeats: List[Double] = (-4 to 36).map(_ / 4.0).toList.filter(_ > -1.0 + 1e-9)

  test("heel angles of every beat, including the lead-in: flat in the first half of a step, up to 22 degrees at the landing, held, down on the return; the chosen heels stay on top") {
    for base <- List(CoupleHeels.Flat, heels); p <- List(Position.Open, Position.Cuddle, Position.Closed); d <- Dancer.values do
      val pl = player(p, HandPlanes.Auto, base)
      val (f1, f2) = windowFeet(d)
      val chosen   = base.of(d)
      pl.poseAt(-1.0).leader.heels shouldBe base.leader // the start pose is the static pose, heels as chosen
      pl.poseAt(-1.0).follower.heels shouldBe base.follower
      for b <- (-1.0 +: sampleBeats) do
        val pose  = if d == Dancer.Leader then pl.poseAt(b).leader else pl.poseAt(b).follower
        val (a1, a2) = if b < 0.0 then (profile(b + 8)._1, 0.0) else profile(b) // the lead-in: only the rise of the first step
        def expected(f: Foot, a: Double) = math.max(if chosen(f) == HeelState.Raised then 22.0 else 0.0, if b <= -1.0 then 0.0 else a)
        withClue(p.toString + " " + d + " beat " + b + ": ") {
          angleDeg(pose, f1) shouldBe expected(f1, a1) +- 1e-6
          angleDeg(pose, f2) shouldBe expected(f2, a2) +- 1e-6
          // the heel state is Raised where the heel is up
          for (f, a) <- List((f1, a1), (f2, a2)) do
            pose.heels(f) shouldBe (if expected(f, a) > 0.0 then HeelState.Raised else HeelState.Flat)
        }
  }

  test("the planted foot of a forward step that raises (leader count 1, follower count 5; Cuddle: both count 1) stays where it is, flat for the first half of the step, then its heel rises") {
    // (dancer, foot that steps forward, planted foot, beat the step starts, beat it lands); the forward steps of counts 7 (leader) and 3 (follower)
    // are the RETURN steps of an earlier raise: their heel is already up and comes down (see the return test)
    val cases = List(
      (Dancer.Leader, Foot.Left, Foot.Right, -1.0, 0.0), // count 1 (the opening half step from the closed start)
      (Dancer.Follower, Foot.Left, Foot.Right, 3.0, 4.0)  // count 5: her L forward
    )
    val cuddleCases = List( // parallel: she steps forward with him, with her opposite foot
      (Dancer.Leader, Foot.Left, Foot.Right, -1.0, 0.0),
      (Dancer.Follower, Foot.Right, Foot.Left, -1.0, 0.0)
    )
    val all = for p <- List(Position.Closed, Position.Open, Position.Cuddle); c <- (if p == Position.Cuddle then cuddleCases else cases) yield (p, c)
    for (p, (d, stepping, planted, from, to)) <- all do
      val pl = player(p)
      def pose(b: Double) = if d == Dancer.Leader then pl.poseAt(b).leader else pl.poseAt(b).follower
      val before = ankle(pose(from), planted)
      val beforeStep = ankle(pose(from), stepping)
      for i <- 1 to 20 do
        val b = from + i / 20.0
        withClue(p.toString + " " + d + " beat " + b + ": ") {
          if i <= 10 then angleDeg(pose(b), planted) shouldBe 0.0 +- 1e-9 // the first half of the step: still flat
          if i > 10 then
            angleDeg(pose(b), planted) should be > 0.0
            pose(b).heels(planted) shouldBe HeelState.Raised
          if i == 20 then angleDeg(pose(b), planted) shouldBe 22.0 +- 1e-9 // the full 22 degrees at the landing
          // the stepping foot keeps the chosen state, except after the pause of count 4, where it is the free foot and starts raised (Marko, 19:41)
          if from == 3.0 then
            val e = if i <= 10 then 22.0 else if i < 20 then 22.0 * (1 - ease((i - 10) / 10.0)) else 0.0
            angleDeg(pose(b), stepping) shouldBe e +- 1e-6
          else angleDeg(pose(b), stepping) shouldBe 0.0 +- 1e-9
          horiz(ankle(pose(b), planted) - before) shouldBe 0.0 +- 0.01 // the planted foot does not move
        }
      // and the stepping foot really travels forward (in the leader's world direction for the leader, mirrored for her)
      horiz(ankle(pose(to), stepping) - beforeStep) should be > 0.1
  }

  private def horiz(v: Vec3): Double = math.hypot(v.x, v.z)

  test("on a BACKWARD step the front foot (the planted one) rises just the same: flat first half, 22 degrees at the landing; the stepping foot stays flat") {
    // windows of backward steps: leader counts 3 (1,2] and 5 (3,4]; face to face the follower steps back on counts 1 (-1,0] and 7 (5,6];
    // in parallel positions (Cuddle) she steps back with him. Count 3 is the RETURN of count 1 (lowering), count 5 raises L.
    val pl = player(Position.Open)
    def l(b: Double) = pl.poseAt(b).leader
    // count 5: R back (3,4], L is the planted front foot
    for b <- List(3.05, 3.25, 3.5) do angleDeg(l(b), Foot.Left) shouldBe 0.0 +- 1e-9
    for b <- List(3.55, 3.75, 3.95) do angleDeg(l(b), Foot.Left) should be > 0.0
    angleDeg(l(4.0), Foot.Left) shouldBe 22.0 +- 1e-9
    // the stepping foot R is the free foot of the pause on count 4: raised there, held in the first half, down in the second (Marko, 19:41)
    for i <- 1 to 20 do
      val e = if i <= 10 then 22.0 else if i < 20 then 22.0 * (1 - ease((i - 10) / 10.0)) else 0.0
      withClue("stepping R i " + i) { angleDeg(l(3.0 + i / 20.0), Foot.Right) shouldBe e +- 1e-6 }
    // monotonic rising in the second half
    val rise = (11 to 20).map(i => angleDeg(l(3.0 + i / 20.0), Foot.Left))
    rise.zip(rise.tail).foreach((a, b) => b should be > a)
    // the follower (face to face) steps back on count 1 (-1,0]: her L is the front foot, up in the second half
    val f = (b: Double) => pl.poseAt(b).follower
    angleDeg(f(-0.6), Foot.Left) shouldBe 0.0 +- 1e-9
    angleDeg(f(-0.25), Foot.Left) should be > 0.0
    angleDeg(f(0.0), Foot.Left) shouldBe 22.0 +- 1e-9
  }

  test("the heel stays up through the weight change and comes down in the second half of the return step: flat exactly when the return step lands") {
    for p <- List(Position.Open, Position.Cuddle, Position.Closed); d <- Dancer.values do
      val pl = player(p)
      def pose(b: Double) = if d == Dancer.Leader then pl.poseAt(b).leader else pl.poseAt(b).follower
      val (f1, f2) = windowFeet(d)
      withClue(p.toString + " " + d + ": ") {
        // first window: up at count 1 (beat 0), held through count 2 (beat 1) and the first half of the return step (beats 1..1.5)
        for b <- List(0.0, 0.25, 0.5, 1.0, 1.25, 1.5) do angleDeg(pose(b), f1) shouldBe 22.0 +- 1e-9
        // the return step lands on count 3 (beat 2): lowered during (1.5, 2], flat at the landing
        val fall = (0 to 10).map(i => angleDeg(pose(1.5 + i / 20.0), f1))
        fall.head shouldBe 22.0 +- 1e-9
        fall.last shouldBe 0.0 +- 1e-9
        fall.zip(fall.tail).foreach((a, b) => b should be <= a + 1e-12)
        fall.zip(fall.tail).foreach((a, b) => math.abs(a - b) should be < 3.5) // smooth: no snap (22 degrees eased over half a beat: at most 3.3 per 1/20 beat)
        angleDeg(pose(2.0), f1) shouldBe 0.0 +- 1e-9
        // pause on count 4 (Marko, 19:41): f1 is the free foot there: flat in the first half of count 3 -> 4, up on 4 and in the first half after
        for b <- List(2.25, 2.5) do angleDeg(pose(b), f1) shouldBe 0.0 +- 1e-9
        for b <- List(3.0, 3.25) do angleDeg(pose(b), f1) shouldBe 22.0 +- 1e-9
        // second window: up at count 5 (beat 4), held through count 6 and the first half of the return (count 7), flat at beat 6
        for b <- List(4.0, 4.5, 5.0, 5.5) do angleDeg(pose(b), f2) shouldBe 22.0 +- 1e-9
        angleDeg(pose(6.0), f2) shouldBe 0.0 +- 1e-9
        angleDeg(pose(7.0), f2) shouldBe 22.0 +- 1e-9 // pause on count 8: f2 is the free foot, raised (Marko, 19:41)
        // the other foot of each window is flat when it is not its window
        angleDeg(pose(4.5), f1) shouldBe 0.0 +- 1e-9
        angleDeg(pose(0.5), f2) shouldBe 0.0 +- 1e-9
      }
    // a chosen raised heel stays at 22 degrees throughout (the heel comes back to the chosen state)
    val pl = player(Position.Open, HandPlanes.Auto, heels)
    angleDeg(pl.poseAt(2.5).leader, Foot.Left) shouldBe 22.0 +- 1e-9
    pl.poseAt(2.5).leader.heels shouldBe heels.leader
    pl.poseAt(0.25, None, heels).leader.heels shouldBe heels.leader.copy(right = HeelState.Raised)
  }

  test("On2: the lead-in goes to the rest stance (a pause frame), nothing is raised there; the forward steps land on counts 1 and 7 = beats 1 and 7") {
    val pl = player(Position.Open, timing = Timing.On2)
    pl.poseAt(-1.0).leader.heels shouldBe FootHeels.Flat
    pl.poseAt(-0.5).leader.heels shouldBe FootHeels.Flat
    pl.poseAt(0.5).leader.heels.right shouldBe HeelState.Flat // transit to count 1 (frame 1): L forward, R planted: still the first half
    angleDeg(pl.poseAt(0.75).leader, Foot.Right) should be > 0.0
    angleDeg(pl.poseAt(1.0).leader, Foot.Right) shouldBe 22.0 +- 1e-9
    angleDeg(pl.poseAt(2.0).leader, Foot.Right) shouldBe 22.0 +- 1e-9 // held
    angleDeg(pl.poseAt(3.0).leader, Foot.Right) shouldBe 0.0 +- 1e-9  // down at the return step's landing (count 3 = beat 3)
    for b <- (0 to 80).map(_ / 10.0) do // the profile is the On1 one, one beat later
      val (a1, a2) = profile(b, 1.0)
      withClue("beat " + b) {
        angleDeg(pl.poseAt(b).leader, Foot.Right) shouldBe a1 +- 1e-6
        angleDeg(pl.poseAt(b).leader, Foot.Left) shouldBe a2 +- 1e-6
      }
  }


  test("beat 0 is the first step landed, the lead-in is a smooth way there") {
    val pl    = player(Position.Open)
    val first = pl.poseAt(-1.0)
    val mid   = pl.poseAt(-0.5)
    val zero  = pl.poseAt(0.0)
    ankle(first.leader, Foot.Left).x should be < ankle(mid.leader, Foot.Left).x
    ankle(mid.leader, Foot.Left).x should be < ankle(zero.leader, Foot.Left).x
    ankle(zero.leader, Foot.Left).x - ankle(first.leader, Foot.Left).x shouldBe 0.5 * cell +- 1e-9
  }

  test("count of the lead-in beat is 8, then 1 2 3 ...") {
    val pl = player(Position.Closed)
    pl.poseAt(-1.0).count shouldBe 8
    pl.poseAt(0.0).count shouldBe 1
    pl.poseAt(2.0).count shouldBe 3
  }

  test("without a lead-in the player behaves as before (figure as defined)") {
    val tl = Timeline.compileOrThrow(BasicStep.figure(Position.Closed))
    val pl = TimelinePlayer(tl)
    pl.leadIn shouldBe None
    val (a, b) = (pl.poseAt(-1.0), pl.poseAt(7.0))
    a.leader shouldBe b.leader
    a.follower shouldBe b.follower
  }

  test("a figure with its own holds keeps them; a plane choice fills in only the hands without a plane") {
    val base = figure("own", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
    val own  = base.copy(segments = base.segments.map(s => s.copy(holds = s.holds.withPlane(Hand.Left, Some(HandPlane.Chest)))))
    val moved = own.startingFrom(Position.Closed, HandPlanes(None, Some(HandPlane.Hip)))
    moved.segments.head.holds.planes.left shouldBe Some(HandPlane.Chest)
    moved.segments.head.holds.planes.right shouldBe Some(HandPlane.Hip)
  }

  test("step offsets are relative to the start anchors: world ankle positions per count (Closed and Open)") {
    // world x offsets in cells from the start, counts 1..8; the leader faces east, the follower west
    // (leader L = follower R and leader R = follower L move the same world distance)
    // (from the closed start pose the first step is a half step; the cumulative steps end in the rest stance)
    val dxLeftRight = Vector(0.5, 0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5) // leader L, follower R
    val dxRightLeft = Vector(0.0, 0, 0, 0, -1, -1, 0, 0)                  // leader R, follower L
    for p <- List(Position.Closed, Position.Open) do
      val pl    = player(p)
      val start = pl.poseAt(-1.0)
      val tol   = 0.01 // the body solver may pull the standing foot up to ~6 mm when the stride is long (reach clamp)
      def delta(b: Double, d: Dancer, f: Foot): Vec3 =
        val now = pl.poseAt(b)
        if d == Dancer.Leader then ankle(now.leader, f) - ankle(start.leader, f)
        else ankle(now.follower, f) - ankle(start.follower, f)
      withClue(p.toString) {
        for k <- 0 until 8 do
          withClue("count " + (k + 1)) {
            delta(k, Dancer.Leader, Foot.Left).x shouldBe (dxLeftRight(k) * cell) +- tol
            delta(k, Dancer.Follower, Foot.Right).x shouldBe (dxLeftRight(k) * cell) +- tol
            delta(k, Dancer.Leader, Foot.Right).x shouldBe (dxRightLeft(k) * cell) +- tol
            delta(k, Dancer.Follower, Foot.Left).x shouldBe (dxRightLeft(k) * cell) +- tol
            for d <- Dancer.values; f <- Foot.values do delta(k, d, f).z shouldBe 0.0 +- tol // nothing moves sideways
          }
      }
  }

  test("counts 4 and 8 hold their position; the loop closes in the rest stance (L half a cell back of the closed start, R home); steps are at most a full cell") {
    for p <- List(Position.Closed, Position.Open) do
      val pl    = player(p)
      val tol   = 0.01
      def feet(b: Double): List[Vec3] =
        val s = pl.poseAt(b); List(ankle(s.leader, Foot.Left), ankle(s.leader, Foot.Right), ankle(s.follower, Foot.Left), ankle(s.follower, Foot.Right))
      withClue(p.toString) {
        for (hold, before) <- List(3.0 -> 2.0, 7.0 -> 6.0); (a, b) <- feet(hold).zip(feet(before)) do (a - b).length shouldBe 0.0 +- 1e-9
        // end of count 8 = the rest stance: world x offsets from the closed start (the leader faces east, the follower west, they mirror)
        // feet order: leader L, leader R, follower L, follower R
        val end = feet(7.0); val st = feet(-1.0)
        def dx(i: Int) = (end(i) - st(i)).x
        dx(0) shouldBe -0.5 * cell +- tol // leader L half a cell back
        dx(3) shouldBe -0.5 * cell +- tol // follower R half a cell forward (her own facing; the same world direction)
        dx(1) shouldBe 0.0 +- tol         // leader R home
        dx(2) shouldBe 0.0 +- tol         // follower L home
        // the loop closes: the second 8-count ends exactly where the first ended, the restart (beat 7 -> 8) is the full-cell count 1
        for i <- 0 until 4 do (feet(15.0)(i) - feet(7.0)(i)).length shouldBe 0.0 +- 1e-9
        (feet(8.0)(0) - feet(7.0)(0)).length shouldBe 1.0 * cell +- tol
        (feet(8.0)(1) - feet(7.0)(1)).length shouldBe 0.0 +- tol
        // beat k to beat k+1 for the whole loop including the restart (beat 7 -> 8 = frame 0)
        for k <- 0 until 8; (a, b) <- feet(k).zip(feet(k + 1)) do (a - b).length should be <= 1.0 * cell + tol
        feet(8.0) shouldBe feet(0.0) // wraps to the first frame
      }
  }

  test("the first step from the closed start pose is a 12 cm half step: only the stepping feet move during the lead-in, by half a cell") {
    for p <- List(Position.Closed, Position.Open, Position.Cuddle) do
      val pl = player(p)
      def feet(b: Double) = { val s = pl.poseAt(b); Map((Dancer.Leader, Foot.Left) -> ankle(s.leader, Foot.Left), (Dancer.Leader, Foot.Right) -> ankle(s.leader, Foot.Right), (Dancer.Follower, Foot.Left) -> ankle(s.follower, Foot.Left), (Dancer.Follower, Foot.Right) -> ankle(s.follower, Foot.Right)) }
      val a = feet(-1.0); val z = feet(0.0)
      withClue(p.toString) {
        (z((Dancer.Leader, Foot.Left)) - a((Dancer.Leader, Foot.Left))).length shouldBe 0.12 +- 0.01
        (z((Dancer.Follower, Foot.Right)) - a((Dancer.Follower, Foot.Right))).length shouldBe 0.12 +- 0.01
        (z((Dancer.Leader, Foot.Right)) - a((Dancer.Leader, Foot.Right))).length shouldBe 0.0 +- 0.01
        (z((Dancer.Follower, Foot.Left)) - a((Dancer.Follower, Foot.Left))).length shouldBe 0.0 +- 0.01
      }
  }

  test("On2: the first step from closed is the half step back into the rest stance (12 cm), the full-cell step then lands on count 2") {
    val pl = player(Position.Open, timing = Timing.On2)
    def lx(b: Double) = ankle(pl.poseAt(b).leader, Foot.Left).x
    (lx(0.0) - lx(-1.0)) shouldBe -0.12 +- 0.01
    (lx(1.0) - lx(0.0)) shouldBe cell +- 0.01
  }

  test("the ending: after the 8-count the feet go back to the closed start pose with a 12 cm half step; nothing else moves") {
    for p <- List(Position.Closed, Position.Open, Position.Cuddle); timing <- List(Timing.On1, Timing.On2) do
      val pl   = player(p, timing = timing)
      val stop = pl.endBeatAfter(3.2) // pressed in the middle of the first round
      val st   = StaticPose.of(p)
      withClue(p.toString + " " + timing) {
        // On1: the rest frame is beat 7 (after count 8); On2: beat 8 (the shifted frame 0, i.e. count 8 sits first)
        stop shouldBe (if timing == Timing.On1 then 7.0 else 8.0)
        pl.endBeatAfter(stop) shouldBe stop // already at rest: ends right there
        pl.endBeatAfter(stop + 0.1) shouldBe stop + 8.0
        val atRest = pl.poseAt(stop, Some(stop))
        val closed = pl.poseAt(stop + pl.EndBeats, Some(stop))
        // at the rest frame the pose is the dance's own rest stance, one beat later it is the static start pose
        samePose(closed.leader, st.leader)
        samePose(closed.follower, st.follower)
        pl.poseAt(stop + 5.0, Some(stop)).leader shouldBe closed.leader // and it stays
        pl.poseAt(stop - 1.0, Some(stop)).leader shouldBe pl.poseAt(stop - 1.0).leader // before the end the dance is unchanged
        // the closing step is a half step: only leader L and follower R move, by half a cell
        val d = List(Foot.Left, Foot.Right).map(f => (ankle(closed.leader, f) - ankle(atRest.leader, f)).length)
        val e = List(Foot.Left, Foot.Right).map(f => (ankle(closed.follower, f) - ankle(atRest.follower, f)).length)
        d(0) shouldBe 0.12 +- 0.01
        d(1) shouldBe 0.0 +- 0.01
        e(0) shouldBe 0.0 +- 0.01
        e(1) shouldBe 0.12 +- 0.01
        // smooth on the way: no foot jumps between 0.05-beat samples
        var prev = pl.poseAt(stop, Some(stop)); var b = stop + 0.05
        while b <= stop + pl.EndBeats do
          val now = pl.poseAt(b, Some(stop))
          for f <- Foot.values do
            (ankle(now.leader, f) - ankle(prev.leader, f)).length should be < 0.03
            (ankle(now.follower, f) - ankle(prev.follower, f)).length should be < 0.03
          prev = now; b += 0.05
      }
  }

  test("without an end, poseAt(beat) is unchanged (endAt defaults to None)") {
    val pl = player(Position.Open)
    for b <- List(-1.0, -0.3, 0.0, 3.5, 7.0, 9.9) do pl.poseAt(b, None).leader shouldBe pl.poseAt(b).leader
  }

  test("the weight is on the stepping foot of each count (leader L R L . R L R .)") {
    val pl = player(Position.Open)
    val w  = Vector(1.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 0.0) // pose.weightOnRight of the follower = leader on L -> 1.0
    for k <- 0 until 8 do
      pl.poseAt(k).leader.weightOnRight shouldBe (1.0 - w(k))
      pl.poseAt(k).follower.weightOnRight shouldBe w(k)
  }

  test("the cell size of the step is the grid cell of the floor") {
    Timeline.CellSize shouldBe FloorGrid.default.cellSize +- 1e-9
  }

  // ---------- Cuddle and every other position: Play keeps the displayed pose ----------

  private def armPoints(d: DancerPose): List[Vec3] =
    List(d.leftArm, d.rightArm).flatten.flatMap(a => List(a.shoulder, a.elbow, a.wrist, a.hand))

  private def samePose(a: DancerPose, b: DancerPose, eps: Double = 1e-9): Unit =
    a.placement.anchor.x shouldBe b.placement.anchor.x +- eps
    a.placement.anchor.z shouldBe b.placement.anchor.z +- eps
    a.placement.yaw shouldBe b.placement.yaw +- eps
    for (x, y) <- List(a.leftLeg.ankle, a.rightLeg.ankle, a.pelvis).zip(List(b.leftLeg.ankle, b.rightLeg.ankle, b.pelvis)) do
      (x - y).length shouldBe 0.0 +- eps
    armPoints(a).size shouldBe armPoints(b).size
    for (x, y) <- armPoints(a).zip(armPoints(b)) do (x - y).length shouldBe 0.0 +- eps
    a.heels shouldBe b.heels
    a.weightOnRight shouldBe b.weightOnRight +- eps

  test("Cuddle and all positions: the lead-in pose (beat -1) equals StaticPose.of, with plane overrides and raised heels: feet, hands, elbows, heels") {
    for p <- Position.values; planes <- planeSets; h <- List(CoupleHeels.Flat, heels) do
      val scene = StaticPose.of(p, planes, h)
      val first = player(p, planes, h).poseAt(-1.0)
      withClue(p.toString + " " + planes + " " + h) {
        samePose(first.leader, scene.leader)
        samePose(first.follower, scene.follower)
      }
  }

  test("the first frame of Play is the static pose, and the dance stays in the displayed position on every beat (Cuddle too)") {
    for p <- Position.values do
      val pl = player(p)
      withClue(p.toString) {
        samePose(pl.poseAt(-1.0).leader, StaticPose.of(p).leader)
        pl.timeline.frames.map(_.position).toSet shouldBe Set(p)
        for b <- List(-1.0, -0.5, 0.0, 2.0, 5.0, 7.0) do
          pl.poseAt(b).leader.placement.anchor.x shouldBe StaticPose.of(p).leader.placement.anchor.x +- 1e-9
          pl.poseAt(b).leader.placement.anchor.z shouldBe StaticPose.of(p).leader.placement.anchor.z +- 1e-9
      }
  }

  test("no discontinuity at the first beat: feet and hands move continuously from the start pose through the lead-in and count 1") {
    for p <- List(Position.Cuddle, Position.Open, Position.Closed) do
      val pl = player(p)
      def pts(b: Double): List[Vec3] =
        val s = pl.poseAt(b)
        List(s.leader, s.follower).flatMap(d => List(ankle(d, Foot.Left), ankle(d, Foot.Right)) ++ armPoints(d).map(Vec3.toWorld(d.placement, _)))
      var prev = pts(-1.0)
      var b = -1.0 + 0.02
      while b <= 0.2 do
        val now = pts(b)
        for (x, y) <- prev.zip(now) do withClue(p.toString + " beat " + b) { (x - y).length should be < 0.03 }
        prev = now
        b += 0.02
  }
