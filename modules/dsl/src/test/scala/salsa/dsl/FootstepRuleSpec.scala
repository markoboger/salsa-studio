package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class FootstepRuleSpec extends AnyFunSuite with Matchers:
  private def timeline(f: Figure, t: Timing = Timing.On1): Timeline = Timeline.compileOrThrow(f, t)

  test("default rule: odd footsteps Leader left / Follower right, even footsteps reversed"):
    for n <- Seq(1, 3, 5, 7, 9) do
      FootstepRule.expectedFoot(Dancer.Leader, n) shouldBe Foot.Left
      FootstepRule.expectedFoot(Dancer.Follower, n) shouldBe Foot.Right
    for n <- Seq(2, 4, 6, 8, 10) do
      FootstepRule.expectedFoot(Dancer.Leader, n) shouldBe Foot.Right
      FootstepRule.expectedFoot(Dancer.Follower, n) shouldBe Foot.Left
    FootstepRule.matches(Dancer.Leader, 4, Foot.Right) shouldBe true
    FootstepRule.matches(Dancer.Leader, 5, Foot.Right) shouldBe false

  test("footstep numbers follow the salsa counts 1 2 3 _ 5 6 7 _, not the beat count"):
    (1 to 8).map(FootstepRule.numberOfCount) shouldBe
      Vector(Some(1), Some(2), Some(3), None, Some(4), Some(5), Some(6), None)
    FootstepRule.numberOfCount(13) shouldBe Some(4) // count 5 of the next bar

  test("BasicStep follows the rule for both dancers: count 5 is footstep 4 (Leader right, Follower left)"):
    val t = timeline(BasicStep.figure(Position.Closed))
    FootstepRule.violations(t) shouldBe empty
    val leader = FootstepRule.footsteps(t).filter(_.dancer == Dancer.Leader)
    leader.map(s => (s.count, s.number, s.foot)) shouldBe Vector(
      (1, 1, Foot.Left), (2, 2, Foot.Right), (3, 3, Foot.Left), (5, 4, Foot.Right), (6, 5, Foot.Left), (7, 6, Foot.Right))
    val follower = FootstepRule.footsteps(t).filter(_.dancer == Dancer.Follower)
    follower.map(s => (s.count, s.number, s.foot)) shouldBe Vector(
      (1, 1, Foot.Right), (2, 2, Foot.Left), (3, 3, Foot.Right), (5, 4, Foot.Left), (6, 5, Foot.Right), (7, 6, Foot.Left))
    leader.exists(_.exception) shouldBe false

  test("BasicStep in every position and On2 follows the rule"):
    for p <- Position.values; tm <- Timing.values do
      withClue(s"${p} ${tm}: ")(FootstepRule.violations(timeline(BasicStep.figure(p), tm)) shouldBe empty)

  test("Koordination, Cucaracha and Guapea follow the rule"):
    for f <- Seq(Koordination.figure(Position.Closed), Cucaracha.figure(Position.Closed), Guapea.figure(Position.Closed)) do
      withClue(s"${f.name}: ")(FootstepRule.violations(timeline(f)) shouldBe empty)

  test("DSL exception: a footstep marked with asException is accepted, the same footstep unmarked is a violation"):
    LF.cells(1).asInstanceOf[Step].exception shouldBe false
    RF.cells(1).asException.exception shouldBe true
    RF.cells(1).asException.foot shouldBe Foot.Right
    // every valid figure alternates the feet from the Leader's left on footstep 1, so a violating footstep is put into a
    // compiled BasicStep timeline directly: count 2 (footstep 2) with the leader's left foot instead of the right
    val t = timeline(BasicStep.figure(Position.Closed))
    def withCount2(step: Step): Timeline =
      t.copy(frames = t.frames.updated(1, t.frames(1).copy(leader = t.frames(1).leader.copy(step = Some(step)))))
    val wrong = LF.rock.asInstanceOf[Step]
    val v = FootstepRule.violations(withCount2(wrong))
    v.map(x => (x.step.dancer, x.step.number, x.step.count, x.step.foot, x.expected)) shouldBe
      Vector((Dancer.Leader, 2, 2, Foot.Left, Foot.Right))
    FootstepRule.violations(withCount2(wrong.asException)) shouldBe empty
    FootstepRule.footstepAt(withCount2(wrong.asException), 1, Dancer.Leader).map(_.exception) shouldBe Some(true)
    // the exception carries over to the follower's mirrored / parallel answer
    RF.forward.asException.mirrored.exception shouldBe true
    RF.forward.asException.parallel.exception shouldBe true

  test("existing DSL code is unchanged: Step(foot, move) and case Step(foot, move) still work"):
    val s: Step = Step(Foot.Left, Move.Forward)
    s.exception shouldBe false
    (s match { case Step(f, m) => (f, m) }) shouldBe (Foot.Left, Move.Forward)
    s shouldBe Step(Foot.Left, Move.Forward, false)
    s.mirrored shouldBe Step(Foot.Right, Move.Back)
