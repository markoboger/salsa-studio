package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Koordination: steps in place, only the weight moves (counts 1 2 3, pause, 5 6 7 mirrored, pause). */
class KoordinationSpec extends AnyFunSuite with Matchers:
  private val allPositions = List(Position.Closed, Position.Open, Position.HalfOpen, Position.Cuddle)
  private def tl(p: Position, timing: Timing = Timing.On1) =
    Timeline.compileOrThrow(Koordination.figure(Position.Closed).startingFrom(p), timing)

  private def home(p: Position, d: Dancer, f: Foot): Vec2 = Timeline.home(f) + p.footOffset(d)

  /** The leader's weight foot after counts 1..8. */
  private val leaderWeight = Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Right)

  test("the figure is named Koordination, one 8-count, valid, and compiles for On1 and On2 in every position") {
    Koordination.Name shouldBe "Koordination"
    val fig = Koordination.figure(Position.Closed)
    fig.name shouldBe "Koordination"
    fig.counts shouldBe 8
    fig.stance shouldBe Vector.empty
    Validation.validate(fig) shouldBe Nil
    for p <- allPositions; timing <- Timing.values do
      withClue(s"$p $timing") { Timeline.compile(Koordination.figure(Position.Closed).startingFrom(p), timing).isRight shouldBe true }
  }

  test("steps on 1 2 3 5 6 7 (L R L, R L R) and pauses on 4 and 8; the follower takes the opposite foot") {
    val steps = Koordination.Counts.map { case s: Step => Some(s.foot); case _ => None }
    steps shouldBe Vector(Some(Foot.Left), Some(Foot.Right), Some(Foot.Left), None, Some(Foot.Right), Some(Foot.Left), Some(Foot.Right), None)
    Koordination.Counts.collect { case s: Step => s.move }.toSet shouldBe Set(Move.Rock)
    val t = tl(Position.Closed)
    t.frames.map(_.follower.step.map(_.foot)) shouldBe
      Vector(Some(Foot.Right), Some(Foot.Left), Some(Foot.Right), None, Some(Foot.Left), Some(Foot.Right), Some(Foot.Left), None)
  }

  test("the feet never move: every foot of both dancers is on its home spot on every count (in place, no travel)") {
    for p <- allPositions do
      val t = tl(p)
      t.beats shouldBe 8
      for k <- 0 until 8; d <- Dancer.values; f <- Foot.values do
        withClue(s"$p count ${k + 1} $d $f") {
          val s = home(p, d, f); val fo = t.frame(k).dancer(d).foot(f)
          fo.x shouldBe s.x +- 1e-12
          fo.z shouldBe s.z +- 1e-12
          t.frame(k).dancer(d).worldFoot(f) shouldBe t.frame(0).dancer(d).worldFoot(f)
        }
  }

  test("the weight goes L R L on 1 2 3, stays on 4, R L R on 5 6 7, stays on 8; the follower is opposite") {
    for p <- allPositions do
      val t = tl(p)
      for k <- 0 until 8 do
        withClue(s"$p count ${k + 1}") {
          t.frame(k).leader.weight shouldBe leaderWeight(k)
          t.frame(k).follower.weight shouldBe leaderWeight(k).other
        }
      t.frame(3).leader.weight shouldBe t.frame(2).leader.weight // 4 is a pause
      t.frame(7).leader.weight shouldBe t.frame(6).leader.weight // 8 is a pause
      t.frame(3).leader.step shouldBe None
      t.frame(7).leader.step shouldBe None
  }

  test("5 6 7 is the same pattern as 1 2 3 with the other foot first") {
    leaderWeight.slice(4, 7) shouldBe leaderWeight.slice(0, 3).map(_.other)
  }

  test("the loop closes: the feet after count 8 are the feet before count 1 (the home spots), the weight is on R as at the start") {
    for p <- allPositions do
      val t = tl(p)
      for d <- Dancer.values; f <- Foot.values do
        withClue(s"$p $d $f") {
          t.frame(7).dancer(d).foot(f).x shouldBe home(p, d, f).x +- 1e-12
          t.frame(7).dancer(d).foot(f).z shouldBe home(p, d, f).z +- 1e-12
        }
      t.frame(7).leader.weight shouldBe Validation.LeaderStartWeight
      t.frame(7).follower.weight shouldBe Validation.LeaderStartWeight.other
  }

