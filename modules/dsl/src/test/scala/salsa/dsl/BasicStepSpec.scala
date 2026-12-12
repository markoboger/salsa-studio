package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The BasicStep: cumulative steps (each value is relative to the foot's previous position) from the rest stance
  * (the leader's L half a cell back of home); where the feet are after each count, in cells from the home positions.
  */
class BasicStepSpec extends AnyFunSuite with Matchers:
  private val cell = Timeline.CellSize

  private def start(p: Position, d: Dancer, f: Foot): Vec2 = Timeline.home(f) + p.footOffset(d)

  /** Leader foot offsets (cells, own facing) after counts 1..8, from the home positions. */
  private val leaderLeft   = Vector(0.5, 0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5)
  private val leaderRight  = Vector(0.0, 0.0, 0.0, 0.0, -1.0, -1.0, 0.0, 0.0)
  private val leaderWeight = Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)
  /** The rest stance, before count 1 and after count 8: the leader's L half a cell back of home, R home. */
  private val stanceLeft  = -0.5
  private val stanceRight = 0.0

  private def timeline(p: Position) = Timeline.compileOrThrow(BasicStep.figure(Position.Closed).startingFrom(p))

  /** Sign of the forward direction of the follower relative to the leader: mirrored positions reverse it. */
  private def followerSign(p: Position): Double = if p.followerRule == FollowerRule.Mirror then -1.0 else 1.0

  private val allPositions = List(Position.Closed, Position.Open, Position.HalfOpen, Position.Cuddle)

  private def check(p: Position): Unit =
    val t = timeline(p)
    t.beats shouldBe 8
    val fs = followerSign(p)
    def at(k: Int, d: Dancer, f: Foot, cells: Double) =
      val s = start(p, d, f); val fo = t.frame(k).dancer(d).foot(f)
      withClue("count " + (k + 1) + " " + d + " " + f) {
        fo.x shouldBe s.x +- 1e-9
        fo.z shouldBe (s.z + cells * cell) +- 1e-9
      }
    withClue(p.toString) {
      for k <- 0 until 8 do
        at(k, Dancer.Leader, Foot.Left, leaderLeft(k)); at(k, Dancer.Leader, Foot.Right, leaderRight(k))
        // the follower steps with the opposite foot: her R follows the leader's L, her L the leader's R
        at(k, Dancer.Follower, Foot.Right, fs * leaderLeft(k)); at(k, Dancer.Follower, Foot.Left, fs * leaderRight(k))
        t.frame(k).leader.weight shouldBe leaderWeight(k)
        t.frame(k).follower.weight shouldBe leaderWeight(k).other
    }

  test("BasicStep foot positions per count in Closed")(check(Position.Closed))
  test("BasicStep foot positions per count in Open")(check(Position.Open))
  test("BasicStep foot positions per count in HalfOpen")(check(Position.HalfOpen))
  test("BasicStep foot positions per count in Cuddle (parallel follower)")(check(Position.Cuddle))

  test("Marko's values: count 1 L forward (+1), 3 L backward (-1), 5 R backward (-1), 7 R forward (+1), each from the foot's previous position") {
    BasicStep.halfForward shouldBe 0.5
    BasicStep.forward shouldBe 1.0
    BasicStep.backward shouldBe -1.0
    BasicStep.halfBackward shouldBe -0.5
    // count 1 lands at +0.5 (his halfForward landing) because the step starts from the rest stance at -0.5
    val t = timeline(Position.Open)
    val s = start(Position.Open, Dancer.Leader, Foot.Left)
    (t.frame(0).leader.left.z - s.z) shouldBe 0.12 +- 1e-9
  }

  test("the rest stance: the leader's L is half a cell (12 cm, half a foot length) back of home; the follower's R is half a cell forward face to face, and by the parallel rule in Cuddle") {
    BasicStep.Stance shouldBe Vector(LF.cells(BasicStep.halfBackward))
    (BasicStep.halfForward * cell) shouldBe 0.12 +- 1e-12
    for p <- allPositions do
      val fig = BasicStep.figure(p)
      fig.stance shouldBe BasicStep.Stance
      // the stance is what the feet are before count 1: count 1 starts from it, so the step distance of count 1 is a full cell
      val t = Timeline.compileOrThrow(fig)
      val fs = followerSign(p)
      withClue(p.toString) {
        (t.frame(0).leader.left.z - t.frame(7).leader.left.z) shouldBe 1.0 * cell +- 1e-9
        (t.frame(7).leader.left.z - start(p, Dancer.Leader, Foot.Left).z) shouldBe stanceLeft * cell +- 1e-9
        // her R: mirrored (face to face) she is half a cell FORWARD (own facing = +0.5 as opposed to his -0.5), parallel she is half back
        (t.frame(7).follower.right.z - start(p, Dancer.Follower, Foot.Right).z) shouldBe fs * stanceLeft * cell +- 1e-9
        (t.frame(7).follower.right.z - start(p, Dancer.Follower, Foot.Right).z).abs shouldBe 0.12 +- 1e-9
      }
    (t(Position.Open).frame(7).follower.right.z - start(Position.Open, Dancer.Follower, Foot.Right).z) should be > 0.0
    (t(Position.Cuddle).frame(7).follower.right.z - start(Position.Cuddle, Dancer.Follower, Foot.Right).z) should be < 0.0
  }

  private def t(p: Position) = Timeline.compileOrThrow(BasicStep.figure(p))

  test("the foot pattern: leader L R L, R L R; follower R L R, L R L; steps on 1 2 3 5 6 7, pauses on 4 and 8") {
    val fig = BasicStep.figure(Position.Closed)
    fig.counts shouldBe 8
    val steps = fig.slots.map(_._2)
    steps.map { case s: Step => Some(s.foot); case _ => None } shouldBe
      Vector(Some(Foot.Left), Some(Foot.Right), Some(Foot.Left), None, Some(Foot.Right), Some(Foot.Left), Some(Foot.Right), None)
    val tl = timeline(Position.Closed)
    tl.frames.map(_.leader.step.map(_.foot)) shouldBe steps.map { case s: Step => Some(s.foot); case _ => None }
    tl.frames.map(_.follower.step.map(_.foot)) shouldBe
      Vector(Some(Foot.Right), Some(Foot.Left), Some(Foot.Right), None, Some(Foot.Left), Some(Foot.Right), Some(Foot.Left), None)
  }

  test("the rocks are pure weight transfers: no foot moves on counts 2 and 6, the weight flag changes") {
    for p <- List(Position.Closed, Position.Open, Position.Cuddle) do
      val tl = timeline(p)
      for (rock, before) <- List(1 -> 0, 5 -> 4); d <- Dancer.values; f <- Foot.values do
        withClue(p.toString + " count " + (rock + 1) + " " + d + " " + f) {
          tl.frame(rock).dancer(d).foot(f) shouldBe tl.frame(before).dancer(d).foot(f)
        }
      tl.frame(0).leader.weight shouldBe Foot.Left
      tl.frame(1).leader.weight shouldBe Foot.Right // count 2: weight onto R
      tl.frame(1).follower.weight shouldBe Foot.Left
      tl.frame(4).leader.weight shouldBe Foot.Right
      tl.frame(5).leader.weight shouldBe Foot.Left // count 6: weight onto L
      tl.frame(5).follower.weight shouldBe Foot.Right
      // the feet are where the previous step left them: L at +0.5 after count 2; R at -1 and L at -0.5 after count 6
      def off(k: Int, f: Foot) = (tl.frame(k).leader.foot(f).z - start(p, Dancer.Leader, f).z) / cell
      off(1, Foot.Left) shouldBe 0.5 +- 1e-9
      off(1, Foot.Right) shouldBe 0.0 +- 1e-9
      off(5, Foot.Right) shouldBe -1.0 +- 1e-9
      off(5, Foot.Left) shouldBe -0.5 +- 1e-9
  }

  test("count 7: the right foot goes forward one cell, from -1 back to home; the left foot stays in the rest stance; the weight goes onto R") {
    for p <- List(Position.Closed, Position.Open, Position.Cuddle) do
      val tl = timeline(p)
      def off(k: Int, d: Dancer, f: Foot) = (tl.frame(k).dancer(d).foot(f).z - start(p, d, f).z) / cell
      val fs = followerSign(p)
      withClue(p.toString) {
        off(5, Dancer.Leader, Foot.Right) shouldBe -1.0 +- 1e-9
        off(6, Dancer.Leader, Foot.Right) shouldBe 0.0 +- 1e-9
        off(6, Dancer.Leader, Foot.Left) shouldBe -0.5 +- 1e-9 // L did not move on count 7
        off(6, Dancer.Follower, Foot.Left) shouldBe 0.0 +- 1e-9
        off(6, Dancer.Follower, Foot.Right) shouldBe fs * -0.5 +- 1e-9
        tl.frame(6).leader.weight shouldBe Foot.Right
        tl.frame(6).follower.weight shouldBe Foot.Left
        tl.frame(6).leader.foot(Foot.Left) shouldBe tl.frame(5).leader.foot(Foot.Left)
      }
  }

  test("counts 4 and 8 hold: no foot moves, the weight stays") {
    for p <- allPositions do
      val tl = timeline(p)
      for (hold, before) <- List(3 -> 2, 7 -> 6); d <- Dancer.values do
        tl.frame(hold).dancer(d) shouldBe tl.frame(before).dancer(d).copy(step = None)
  }

  test("the loop closes at count 8 in the rest stance, for the leader and the follower: L half a cell back, R home (her R half a cell forward face to face); the weight is the start weight") {
    for p <- allPositions do
      val tl = timeline(p)
      val fs = followerSign(p)
      def off(d: Dancer, f: Foot) = (tl.frame(7).dancer(d).foot(f).z - start(p, d, f).z) / cell
      withClue(p.toString) {
        off(Dancer.Leader, Foot.Left) shouldBe stanceLeft +- 1e-9
        off(Dancer.Leader, Foot.Right) shouldBe stanceRight +- 1e-9
        off(Dancer.Follower, Foot.Right) shouldBe fs * stanceLeft +- 1e-9
        off(Dancer.Follower, Foot.Left) shouldBe fs * stanceRight +- 1e-9
        tl.frame(7).leader.weight shouldBe Validation.LeaderStartWeight
        tl.frame(7).follower.weight shouldBe Validation.LeaderStartWeight.other
        // sideways nothing moved
        for d <- Dancer.values; f <- Foot.values do tl.frame(7).dancer(d).foot(f).x shouldBe start(p, d, f).x +- 1e-9
      }
  }

  test("the restart jump is 0: the feet after count 8 equal the feet before count 1, and the second 8-count repeats the first exactly") {
    for p <- allPositions do
      val twice = Timeline.compileOrThrow(BasicStep.figure(p).repeat(2))
      withClue(p.toString) {
        twice.beats shouldBe 16
        for k <- 0 until 8; d <- Dancer.values do
          twice.frame(k + 8).dancer(d).copy(step = None) shouldBe twice.frame(k).dancer(d).copy(step = None)
        // and the feet of the first beat of the second round start from where the first round ended: count 1 is a full cell
        (twice.frame(8).leader.left.z - twice.frame(7).leader.left.z) shouldBe 1.0 * cell +- 1e-9
        (twice.frame(8).leader.right - twice.frame(7).leader.right).length shouldBe 0.0 +- 1e-9
        // no foot moves more than a full cell on any count of any round (no 1.5-cell restart jump any more)
        for k <- 0 until 16; d <- Dancer.values; f <- Foot.values do
          (twice.frame(k).dancer(d).foot(f) - twice.frame(k - 1).dancer(d).foot(f)).length should be <= 1.0 * cell + 1e-9
      }
  }

  test("every step is at most a full cell between consecutive beats, including the loop restart") {
    for p <- allPositions do
      val tl = timeline(p)
      for k <- 0 until 8; d <- Dancer.values; f <- Foot.values do
        val a = tl.frame(k - 1).dancer(d).foot(f); val b = tl.frame(k).dancer(d).foot(f)
        withClue(p.toString + " count " + (k + 1)) { (b - a).length should be <= 1.0 * cell + 1e-9 }
  }

  test("the table of the BasicStep object: cumulative values of Marko's 17:20 version") {
    BasicStep.Counts shouldBe Vector(LF.cells(1.0), RF.rock, LF.cells(-1.0), pause, RF.cells(-1.0), LF.rock, RF.cells(1.0), pause)
  }

  test("in the world: leader faces east, follower west in Open, so the same steps point opposite ways") {
    val tl = Timeline.compileOrThrow(BasicStep.figure(Position.Open))
    val l0 = tl.frame(0).leader; val f0 = tl.frame(0).follower
    val ls = Timeline.home(Foot.Left) + Position.Open.footOffset(Dancer.Leader)
    val fs = Timeline.home(Foot.Right) + Position.Open.footOffset(Dancer.Follower)
    (l0.worldFoot(Foot.Left).x - l0.placement.toWorld(ls).x) shouldBe 0.5 * cell +- 1e-9 // leader forward = +x
    (f0.worldFoot(Foot.Right).x - f0.placement.toWorld(fs).x) shouldBe 0.5 * cell +- 1e-9 // follower back = +x too
  }

  test("Cells is relative to the foot's previous position, takes half cells and mirrors; the figure validates (weights alternate)") {
    Move.Cells(0.5).mirrored shouldBe Move.Cells(-0.5)
    Move.Cells(2).mirrored shouldBe Move.Cells(-2.0)
    Move.Rock.mirrored shouldBe Move.Rock
    Timeline.target(LF.cells(0.5), Timeline.home(Foot.Left)).z shouldBe 0.12 +- 1e-9
    // relative: from z = 0.10 one cell forward is 0.34, two steps add up
    Timeline.target(LF.cells(1.0), Vec2(Timeline.home(Foot.Left).x, 0.10)).z shouldBe (0.10 + cell) +- 1e-9
    val twoSteps = Timeline.target(LF.cells(-1.0), Timeline.target(LF.cells(1.0), Timeline.home(Foot.Left)))
    twoSteps.z shouldBe 0.0 +- 1e-9
    Validation.validate(BasicStep.figure(Position.Closed)) shouldBe Nil
  }

  test("a figure without a stance starts with the feet together; a stance survives andThen, repeat, in and startingFrom") {
    val plain = figure("plain", Position.Closed)(LF.cells(1.0), RF.replace, LF.cells(-1.0), pause, pause, pause, pause, pause)
    plain.stance shouldBe Vector.empty
    val tl = Timeline.compileOrThrow(plain)
    tl.frame(0).leader.left.z shouldBe cell +- 1e-9 // relative to home (feet together)
    val b = BasicStep.figure(Position.Closed)
    b.andThen(plain).stance shouldBe BasicStep.Stance
    b.repeat(2).stance shouldBe BasicStep.Stance
    b.in(Position.Open).stance shouldBe BasicStep.Stance
    b.startingFrom(Position.Cuddle).stance shouldBe BasicStep.Stance
    b.withStance().stance shouldBe Vector.empty
  }

  test("which moves are forward steps: Forward and positive Cells; backward, rock, replace and the rest are not") {
    Move.Forward.isForward shouldBe true
    Move.Cells(0.5).isForward shouldBe true
    Move.Cells(1.0).isForward shouldBe true
    Move.Cells(-1.0).isForward shouldBe false
    Move.Cells(0.0).isForward shouldBe false
    List(Move.Back, Move.Side, Move.Replace, Move.Close, Move.InPlace, Move.Rock, Move.Home, Move.BothHome).foreach(_.isForward shouldBe false)
    // in the BasicStep the forward steps are leader counts 1 and 7, follower (mirrored) counts 3 and 5
    val tl = timeline(Position.Closed)
    tl.frames.map(_.leader.step.exists(_.move.isForward)) shouldBe Vector(true, false, false, false, false, false, true, false)
    tl.frames.map(_.follower.step.exists(_.move.isForward)) shouldBe Vector(false, false, true, false, true, false, false, false)
    // Cuddle (parallel): she steps forward when he does
    timeline(Position.Cuddle).frames.map(_.follower.step.exists(_.move.isForward)) shouldBe Vector(true, false, false, false, false, false, true, false)
  }

  test("startingFrom moves the base-position segments and takes the position's default holds and planes") {
    val f = BasicStep.figure(Position.Closed).startingFrom(Position.Open, HandPlanes(Some(HandPlane.Chest), None))
    f.segments.map(_.position).toSet shouldBe Set(Position.Open)
    f.segments.head.holds.planes.left shouldBe Some(HandPlane.Chest)
    f.segments.head.holds.planes.right shouldBe Position.Open.defaultPlanes.right
    Validation.validate(f) shouldBe Nil
  }
