package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Guapea: the BasicStep with the leader's L BACK on 1 and a small sideways R on 5 (R home on 7); the follower keeps her BasicStep. */
class GuapeaSpec extends AnyFunSuite with Matchers:
  private val allPositions = List(Position.Closed, Position.Open, Position.HalfOpen, Position.Cuddle)
  private def tl(p: Position, timing: Timing = Timing.On1) =
    Timeline.compileOrThrow(Guapea.figure(Position.Closed).startingFrom(p), timing)
  private def basic(p: Position, timing: Timing = Timing.On1) =
    Timeline.compileOrThrow(BasicStep.figure(Position.Closed).startingFrom(p), timing)
  private val Tol = 1e-9

  test("the figure is named Guapea, one 8-count with the BasicStep's rest stance, valid, and compiles for On1 and On2 in every position") {
    Guapea.Name shouldBe "Guapea"
    val fig = Guapea.figure(Position.Closed)
    fig.name shouldBe "Guapea"
    fig.counts shouldBe 8
    fig.stance shouldBe BasicStep.Stance
    Validation.validate(fig) shouldBe Nil
    for p <- Position.values.toList; timing <- Timing.values do
      withClue(s"$p $timing") { Timeline.compile(Guapea.figure(Position.Closed).startingFrom(p), timing).isRight shouldBe true }
  }

  test("the leader's steps: L back on 1, R rock, L forward on 3, pause, R sideways on 5, L rock, R home on 7, pause") {
    val steps = Guapea.Counts.map { case s: Step => Some(s.foot); case _ => None }
    steps shouldBe Vector(Some(Foot.Left), Some(Foot.Right), Some(Foot.Left), None, Some(Foot.Right), Some(Foot.Left), Some(Foot.Right), None)
    Guapea.Counts(0) shouldBe Step(Foot.Left, Move.Cells(-1.0))
    Guapea.Counts(1) shouldBe Step(Foot.Right, Move.Rock)
    Guapea.Counts(2) shouldBe Step(Foot.Left, Move.Cells(1.0))
    Guapea.Counts(4) shouldBe Step(Foot.Right, Move.SideCells(Guapea.SideStepCells))
    Guapea.Counts(5) shouldBe Step(Foot.Left, Move.Rock)
    Guapea.Counts(6) shouldBe Step(Foot.Right, Move.Home)
    // count 1 is the BasicStep's count 1 reversed: same foot, opposite direction
    BasicStep.Counts(0) shouldBe Step(Foot.Left, Move.Cells(1.0))
  }

  test("the follower dances EXACTLY her BasicStep, in every position and timing: same steps, same feet, same weight on every count") {
    for p <- Position.values.toList; timing <- Timing.values do
      val g = tl(p, timing); val b = basic(p, timing)
      withClue(s"$p $timing") {
        g.frames.map(_.follower) shouldBe b.frames.map(_.follower)
        g.frames.map(_.follower.step) shouldBe b.frames.map(_.follower.step)
      }
  }

  test("the leader's count 1 goes BACKWARD (his own facing), the BasicStep's goes forward; the follower steps backward in hers, so they move apart") {
    for p <- allPositions do
      val g = tl(p); val b = basic(p)
      // the L foot: the BasicStep lands half a cell ahead of home, Guapea one and a half cells... behind the BasicStep's spot by 2 cells
      (g.frame(0).leader.left.z - b.frame(0).leader.left.z) shouldBe -2 * Timeline.CellSize +- Tol
      (g.frame(0).leader.left.z - g.frame(7).leader.left.z) shouldBe -Timeline.CellSize +- Tol // one cell back from the rest stance
      g.frame(0).leader.step shouldBe Some(Step(Foot.Left, Move.Cells(-1.0)))
  }

  /** World positions per count, closed: (leader L, leader R, follower L, follower R), x and z in metres. */
  private val expected: Vector[(Vec2, Vec2, Vec2, Vec2)] = Vector(
    (Vec2(-0.51, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.27, -0.01)), // 1
    (Vec2(-0.51, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.27, -0.01)), // 2
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.03, -0.01)), // 3
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.03, -0.01)), // 4
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.31), Vec2(-0.09, 0.21), Vec2(0.03, -0.01)), // 5
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.31), Vec2(-0.09, 0.21), Vec2(0.03, -0.01)), // 6
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.03, -0.01)), // 7
    (Vec2(-0.27, -0.11), Vec2(-0.15, 0.11), Vec2(0.15, 0.21), Vec2(0.03, -0.01))  // 8
  )

  test("foot positions per count in the closed position (world x, z in metres), both dancers") {
    val t = tl(Position.Closed)
    for k <- 0 until 8 do
      val (ll, lr, fl, fr) = expected(k)
      val fr0 = t.frame(k)
      def near(a: Vec2, b: Vec2, what: String) = withClue(s"count ${k + 1} $what: ") { a.x shouldBe b.x +- 1e-9; a.z shouldBe b.z +- 1e-9 }
      near(fr0.leader.worldFoot(Foot.Left), ll, "leader L")
      near(fr0.leader.worldFoot(Foot.Right), lr, "leader R")
      near(fr0.follower.worldFoot(Foot.Left), fl, "follower L")
      near(fr0.follower.worldFoot(Foot.Right), fr, "follower R")
  }

  test("the weight per count: leader L R L L R L R R, the follower always on the opposite foot") {
    val leader = Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)
    for p <- allPositions do
      val t = tl(p)
      for k <- 0 until 8 do
        withClue(s"$p count ${k + 1}") {
          t.frame(k).leader.weight shouldBe leader(k)
          t.frame(k).follower.weight shouldBe leader(k).other
        }
      t.frame(3).leader.step shouldBe None
      t.frame(7).leader.step shouldBe None
  }

  test("count 5: the leader's R steps sideways, out to its own side, by SideStepMetres, with the forward/back position unchanged; count 7 brings it home") {
    Guapea.SideStepMetres shouldBe 0.20 +- 1e-12
    for p <- allPositions do
      val t = tl(p)
      val before = t.frame(3).leader.right; val after = t.frame(4).leader.right
      (after.x - before.x) shouldBe -Guapea.SideStepMetres +- Tol // R is at dancer-local -x: further out to his right
      after.z shouldBe before.z +- Tol                              // no forward/back movement
      t.frame(5).leader.right shouldBe after                        // 6: a rock, nothing moves
      t.frame(6).leader.right shouldBe Timeline.home(Foot.Right) + p.footOffset(Dancer.Leader)
  }

  test("the loop closes: after count 8 both dancers' feet are where they were before count 1 (the rest stance), the weight R as at the start") {
    for p <- Position.values.toList do
      val t = tl(p)
      val before = t.frame(-1) // the frame before count 1 is the frame after count 8 (cyclic timeline)
      before shouldBe t.frame(7)
      for d <- Dancer.values; f <- Foot.values do
        withClue(s"$p $d $f") {
          val home = Timeline.home(f) + p.footOffset(d)
          // the rest stance: the leader's stance steps, and the follower's derived by the position's rule
          val stanceSteps = if d == Dancer.Leader then BasicStep.Stance else BasicStep.Stance.map(p.followerRule.apply)
          val stance = stanceSteps.collectFirst { case Step(ft, Move.Cells(n)) if ft == f => Vec2(0, n * Timeline.CellSize) }.getOrElse(Vec2.Zero)
          t.frame(7).dancer(d).foot(f).x shouldBe (home + stance).x +- Tol
          t.frame(7).dancer(d).foot(f).z shouldBe (home + stance).z +- Tol
        }
      t.frame(7).leader.weight shouldBe Validation.LeaderStartWeight
      t.frame(7).follower.weight shouldBe Validation.LeaderStartWeight.other
  }

  test("the follower's feet after count 8 are the BasicStep's rest stance: her R half a cell ahead of home, face to face") {
    val t = tl(Position.Closed)
    t.frame(7).follower.right.z shouldBe (Timeline.home(Foot.Right).z + 0.5 * Timeline.CellSize) +- Tol
  }
