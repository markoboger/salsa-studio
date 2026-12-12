package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The follower track (Segment.followerFrom, Figure.followerDances): the follower steps independently of the leader. */
class FollowerTrackSpec extends AnyFunSuite with Matchers:
  private val leaderSlots: Vector[Slot] = Vector(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
  private val base = figure("base", Position.Closed)(leaderSlots*)

  test("without a follower track the follower answers the leader's slots, mirrored face to face") {
    base.segments.head.followerFrom shouldBe None
    base.followerSlots shouldBe leaderSlots
    val t = Timeline.compileOrThrow(base)
    t.frames.map(_.follower.step) shouldBe leaderSlots.map { case s: Step => Some(Position.Closed.followerRule(s)); case _ => None }
  }

  test("a follower track makes her step on her own slots while the leader keeps his") {
    val own: Vector[Slot] = Vector(LF.back, RF.replace, LF.forward, pause, RF.forward, LF.replace, RF.back, pause)
    val fig = base.followerDances(own*)
    val t = Timeline.compileOrThrow(fig)
    t.frames.map(_.leader.step) shouldBe leaderSlots.map { case s: Step => Some(s); case _ => None }
    t.frames.map(_.follower.step) shouldBe own.map { case s: Step => Some(Position.Closed.followerRule(s)); case _ => None }
    // and the leader is exactly what he was without the track
    val plain = Timeline.compileOrThrow(base)
    t.frames.map(_.leader) shouldBe plain.frames.map(_.leader)
  }

  test("the follower track is derived by the position's rule: mirrored face to face, parallel in Cuddle") {
    val own: Vector[Slot] = Vector(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
    val fig = base.followerDances(own*)
    Timeline.compileOrThrow(fig.startingFrom(Position.Closed)).frame(0).follower.step shouldBe Some(Step(Foot.Right, Move.Back))
    Timeline.compileOrThrow(fig.startingFrom(Position.Cuddle)).frame(0).follower.step shouldBe Some(Step(Foot.Right, Move.Forward))
  }

  test("she can step while he pauses and pause while he steps") {
    val own: Vector[Slot] = Vector(pause, LF.replace, RF.close, LF.back, RF.back, LF.replace, RF.close, pause)
    val fig = base.followerDances(own*)
    val t = Timeline.compileOrThrow(fig)
    t.frame(0).leader.step shouldBe Some(Step(Foot.Left, Move.Forward))
    t.frame(0).follower.step shouldBe None
    t.frame(3).leader.step shouldBe None
    t.frame(3).follower.step shouldBe Some(Step(Foot.Right, Move.Forward)) // her L.back, mirrored
  }

  test("validation: the track needs one slot per count") {
    val short = base.followerDances(pause, pause, pause)
    Validation.validate(short) shouldBe List(ValidationError.FollowerTrackLength("base", 0, 8, 3))
    Timeline.compile(short).isLeft shouldBe true
    Validation.validate(short).head.message should include("follower track has 3 counts but the segment has 8")
  }

  test("validation: the track's feet alternate like the leader's (the weight is on R at the start, so L goes first)") {
    val bad = base.followerDances(RF.forward, LF.replace, RF.close, pause, LF.back, RF.replace, LF.close, pause)
    val errs = Validation.validate(bad)
    errs shouldBe List(ValidationError.FollowerWeightAlreadyOnFoot("base", 0, RF.forward))
    errs.head.message should include("the weight is already on that foot")
    Validation.validate(base.followerDances(leaderSlots*)) shouldBe Nil
  }

  test("followerDances needs a figure of exactly one segment") {
    val two = base andThen base
    an[IllegalArgumentException] should be thrownBy two.followerDances(leaderSlots*)
  }

  test("repeat, in and startingFrom keep the track; andThen's slots stay aligned with the follower slots") {
    val own: Vector[Slot] = Vector(LF.back, RF.replace, LF.forward, pause, RF.forward, LF.replace, RF.back, pause)
    val fig = base.followerDances(own*)
    fig.startingFrom(Position.Open).segments.head.followerFrom shouldBe Some(own)
    fig.in(Position.Open).segments.head.followerFrom shouldBe Some(own)
    fig.repeat(2).segments.map(_.followerFrom) shouldBe Vector(Some(own), Some(own))
    fig.repeat(2).followerSlots shouldBe (own ++ own)
    fig.repeat(2).slots.size shouldBe fig.repeat(2).followerSlots.size
  }
