package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

class FootstepReviewSpec extends AnyFunSuite with Matchers:
  private val basic = Timeline.compileOrThrow(BasicStep.figure(Position.Closed))

  private def fp(d: Dancer, f: Foot, beats: Vector[Int]): Footprint =
    Footprint(d, f, beats.map(MotionFootprints.countOf), beats, Vec2(0.1, 0.0), 0.0, FootContact.Whole,
      FootprintStatus.Completed, Vector(FootprintKey("Crossbody Lead", Timing.On1, d, Math.floorMod(beats.head, 8))))

  /** A salsa-like capture: on counts 1 2 3 5 6 7 the stepping foot (by the rule) moves on, the other foot stays. */
  private def salsaSole(d: Dancer, f: Foot, k: Int): SoleMark =
    val bar   = Math.floorDiv(k, 8)
    val count = MotionFootprints.countOf(k)
    val steps = FootstepRule.numberOfCount(count).exists(n => FootstepRule.matches(d, n, f))
    val x0    = (if d == Dancer.Leader then -0.3 else 0.3) + (if f == Foot.Left then 0.08 else -0.08)
    val z     = if steps then 0.2 * (bar * 3 + (count + 1) / 2) else 0.0
    SoleMark(Vec2(x0, z), 0.0, if f == Foot.Right then 0.0 else 0.02)

  test("video-driven Basic Step: every DSL footprint follows the rule, nothing is flagged"):
    val player = TimelinePlayer(basic)
    for beat <- Seq(0.0, 2.0, 4.0, 6.5) do
      val prints = Footprints.at(player, beat, k => player.poseAt(k.toDouble))
      val c = FootstepReview.checkDsl(prints, basic)
      c.shown shouldBe prints
      c.review shouldBe empty

  test("video-driven Basic Step: a footprint on the wrong foot is not drawn and flagged; marked exception drawn"):
    val player = TimelinePlayer(basic)
    val prints = Footprints.at(player, 1.0, k => player.poseAt(k.toDouble))
    // count 2 = footstep 2: leader right; pretend the analysis put it on the left foot
    val i = prints.indexWhere(p => p.dancer == Dancer.Leader && p.counts.contains(2) && p.foot == Foot.Right)
    i should be >= 0
    val wrong = prints.updated(i, prints(i).copy(foot = Foot.Left))
    val c = FootstepReview.checkDsl(wrong, basic)
    c.shown should not contain wrong(i)
    c.shown.size shouldBe wrong.size - 1
    // the mark "7·2" of the leader's right foot: both counts are even footsteps, so both are flagged
    c.review.map(r => (r.dancer, r.foot, r.number, r.count, r.expected, r.reason)) shouldBe
      Vector((Dancer.Leader, Foot.Left, 6, 7, Some(Foot.Right), FootstepReviewReason.OtherFoot),
        (Dancer.Leader, Foot.Left, 2, 2, Some(Foot.Right), FootstepReviewReason.OtherFoot))
    // the same footstep marked as an exception in the DSL is drawn
    val marked = basic.copy(frames = basic.frames.updated(1, basic.frames(1).copy(leader = basic.frames(1).leader.copy(
      step = basic.frames(1).leader.step.map(_.copy(foot = Foot.Left).asException)))))
    val e = FootstepReview.checkDsl(wrong, marked)
    e.shown shouldBe wrong
    e.review shouldBe empty

  private val wrongCount2Rule: (Dancer, Int) => CapturedCountStep = (d, k) =>
    if d == Dancer.Leader && MotionFootprints.countOf(k) == 2 then CapturedCountStep.Stepping(Foot.Left)
    else MotionFootprints.defaultCountStep(d, k)

  test("capture: footsteps matching the rule are drawn, a wrong-foot step is flagged"):
    val prints = MotionFootprints.captured("Crossbody Lead", 3.2, salsaSole, countStep = wrongCount2Rule).filterNot(_.stance)
    val c = FootstepReview.checkCaptured(prints)
    c.shown should not be empty
    c.shown.foreach { p =>
      withClue(p.toString)(
        p.counts.exists(count => FootstepRule.numberOfCount(count).exists(n => FootstepRule.matches(p.dancer, n, p.foot))) shouldBe true)
    }
    c.review should not be empty
    c.review.foreach { r =>
      FootstepRule.numberOfCount(r.count).foreach(n => FootstepRule.matches(r.dancer, n, r.foot) shouldBe false)
    }
    // the leader's left foot on counts 2 and 7 (even footsteps, Leader right) is in the review list
    c.review.exists(r => r.dancer == Dancer.Leader && r.foot == Foot.Left && r.count == 2) shouldBe true
    prints.foreach(p => (c.shown.contains(p) || c.review.exists(r => r.dancer == p.dancer && r.foot == p.foot)) shouldBe true)

  test("capture: an explicitly marked exception is drawn instead of flagged"):
    val prints = MotionFootprints.captured("Crossbody Lead", 3.2, salsaSole, countStep = wrongCount2Rule).filterNot(_.stance)
    val before = FootstepReview.checkCaptured(prints)
    val exc: FootstepReview.Exceptions = (d, count) => d == Dancer.Leader && count == 2
    val after = FootstepReview.checkCaptured(prints, exc)
    after.shown.exists(p => p.dancer == Dancer.Leader && p.foot == Foot.Left && p.counts.contains(2)) shouldBe true
    after.review.exists(r => r.dancer == Dancer.Leader && r.foot == Foot.Left && r.count == 2) shouldBe false
    after.review.size should be < before.review.size

  test("capture: a mark on a pause count (4 or 8) is flagged as a pause"):
    val c = FootstepReview.checkCaptured(Vector(fp(Dancer.Leader, Foot.Left, Vector(3))))
    c.shown shouldBe empty
    c.review.map(r => (r.count, r.reason)) shouldBe Vector((4, FootstepReviewReason.PauseCount))

  test("exceptions marked in the DSL figure are read by dancer and count"):
    val marked = basic.copy(frames = basic.frames.updated(4, basic.frames(4).copy(leader = basic.frames(4).leader.copy(
      step = basic.frames(4).leader.step.map(_.asException)))))
    val exc = FootstepReview.exceptionsOf(marked)
    exc(Dancer.Leader, 5) shouldBe true
    exc(Dancer.Leader, 13) shouldBe true
    exc(Dancer.Follower, 5) shouldBe false
    FootstepReview.exceptionsOf(basic)(Dancer.Leader, 5) shouldBe false
