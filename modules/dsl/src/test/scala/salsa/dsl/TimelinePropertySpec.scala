package salsa.dsl

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class TimelinePropertySpec extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:
  val basic: Figure =
    figure("basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  val positions: Gen[Position] = Gen.oneOf(Position.values.toIndexedSeq)
  val timings: Gen[Timing]     = Gen.oneOf(Timing.values.toIndexedSeq)

  test("repeat(n) yields n copies of the same frames") {
    forAll(Gen.choose(1, 6), timings) { (n, timing) =>
      val one  = Timeline.compileOrThrow(basic, timing)
      val many = Timeline.compileOrThrow(basic.repeat(n), timing)
      many.beats shouldBe n * one.beats
      for i <- 0 until many.beats do
        many.frames(i).leader shouldBe one.frames(i % 8).leader
        many.frames(i).follower shouldBe one.frames(i % 8).follower
    }
  }

  test("the follower's footwork is the position's rule applied to the leader's") {
    forAll(positions, timings) { (pos, timing) =>
      val fig = if pos == Position.Closed then basic else basic.in(pos)
      for fr <- Timeline.compileOrThrow(fig, timing).frames do
        fr.follower.step shouldBe fr.leader.step.map(pos.followerRule(_))
    }
  }

  test("the weight always rests on the foot that stepped last") {
    forAll(timings) { timing =>
      for fr <- Timeline.compileOrThrow(basic, timing).frames; s <- fr.leader.step do fr.leader.weight shouldBe s.foot
    }
  }

  private val allMoves: Seq[Move] = Seq(
    Move.Forward, Move.Back, Move.Side, Move.Replace, Move.Close, Move.InPlace, Move.Rock, Move.Home, Move.BothHome,
    Move.Cells(1), Move.Cells(-2), Move.Cells(0))

  test("mirroring twice is the identity") {
    forAll(Gen.oneOf(Foot.values.toIndexedSeq), Gen.oneOf(allMoves)) { (f, m) =>
      Step(f, m).mirrored.mirrored shouldBe Step(f, m)
    }
  }
