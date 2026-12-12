package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class TimelineSpec extends AnyFunSuite with Matchers:
  val front: Figure = figure("front", Position.Closed)(LF.forward, RF.replace, LF.close, pause)
  val back: Figure  = figure("back", Position.Closed)(RF.back, LF.replace, RF.close, pause)
  val basic: Figure = (front andThen back).named("basic")

  def steppingCounts(t: Timeline): Vector[Int] = t.frames.filter(_.leader.step.isDefined).map(_.count)

  test("On1 basic steps on 1-2-3 and 5-6-7 and pauses on 4 and 8") {
    val t = Timeline.compileOrThrow(basic, Timing.On1)
    t.beats shouldBe 8
    t.frames.map(_.count) shouldBe (1 to 8).toVector
    steppingCounts(t) shouldBe Vector(1, 2, 3, 5, 6, 7)
    t.frames.filter(_.leader.step.isEmpty).map(_.count) shouldBe Vector(4, 8)
  }

  test("On2 shifts every step by one count: breaks on 2 and 6, pauses on 1 and 5") {
    val on1 = Timeline.compileOrThrow(basic, Timing.On1)
    val on2 = Timeline.compileOrThrow(basic, Timing.On2)
    steppingCounts(on2) shouldBe Vector(2, 3, 4, 6, 7, 8)
    on2.frames.find(_.count == 2).get.leader.step shouldBe Some(LF.forward)
    on2.frames.find(_.count == 6).get.leader.step shouldBe Some(RF.back)
    for k <- 0 until 8 do on2.frame(k + 1).leader shouldBe on1.frame(k).leader
  }

  test("the leader's forward break moves the left foot forward, the follower answers with the right foot back") {
    val f1 = Timeline.compileOrThrow(basic).frame(0)
    f1.leader.step shouldBe Some(LF.forward)
    f1.follower.step shouldBe Some(RF.back)
    f1.leader.left shouldBe Vec2(Timeline.HalfStance, Timeline.StepLength)
    // the follower's feet are shifted by the closed leg offset (towards her left, +x)
    f1.follower.right shouldBe Vec2(-Timeline.HalfStance + Position.Closed.ClosedLegOffset, -Timeline.StepLength)
    f1.leader.weight shouldBe Foot.Left
    f1.follower.weight shouldBe Foot.Right
  }

  test("in closed position both dancers travel the same way along the slot on every beat (mirroring)") {
    val t = Timeline.compileOrThrow(basic)
    for fr <- t.frames do
      val l = fr.leader.worldFoot(Foot.Left)
      val f = fr.follower.worldFoot(Foot.Right)
      (l.x - fr.leader.placement.anchor.x) shouldBe (f.x - fr.follower.placement.anchor.x) +- 1e-9
      // the follower's feet are shifted by the closed leg offset towards the leader's right (+z)
      f.z - l.z shouldBe Position.Closed.ClosedLegOffset +- 1e-9
  }

  test("the basic returns to the start pose so the loop is seamless") {
    val t    = Timeline.compileOrThrow(basic)
    val last = t.frames.last
    last.leader.left shouldBe Timeline.home(Foot.Left)
    last.leader.right shouldBe Timeline.home(Foot.Right)
    last.leader.weight shouldBe Validation.LeaderStartWeight
  }

  test("andThen concatenates counts and repeat multiplies them") {
    (front andThen back).counts shouldBe 8
    basic.repeat(3).counts shouldBe 24
    basic.repeat(1) shouldBe basic
    an[IllegalArgumentException] should be thrownBy basic.repeat(0)
    Timeline.compileOrThrow(basic.repeat(2)).frames.map(_.count) shouldBe ((1 to 8) ++ (1 to 8)).toVector
  }

  test("in(position) changes placement and holds") {
    val open = basic.in(Position.Open)
    val t    = Timeline.compileOrThrow(open)
    t.frames.head.position shouldBe Position.Open
    t.frames.head.holds.handholds shouldBe Set(HandHold.BothHands)
    t.frames.head.leader.placement.anchor.x shouldBe (Position.OpenCentreX - Position.OpenHalfSpacing)
  }

  test("a custom hold replaces the position's holds") {
    val t = Timeline.compileOrThrow(basic.in(Position.Open, HandHold.RightLeft, L.left on F.back))
    t.frames.head.holds shouldBe Holds(Set(HandHold.RightLeft), Set(L.left on F.back), None)
  }

  test("shadow position uses parallel footwork") {
    val shadow = basic.in(Position.ShadowFollower)
    val f1     = Timeline.compileOrThrow(shadow).frame(0)
    f1.follower.step shouldBe Some(RF.forward)
  }
