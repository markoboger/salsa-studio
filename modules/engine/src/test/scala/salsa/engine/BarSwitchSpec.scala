package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{HandHold, Position, Timing}

class BarSwitchSpec extends AnyFunSuite with Matchers:
  private val Base   = Selection(Timing.On1, "BasicStep", Some(Position.Closed), HandHold.LeftRight)
  private val Other  = Base.copy(figure = "Cucaracha")
  private val Third  = Base.copy(figure = "Guapea")
  private val NotPlaying = false
  private val Playing    = true

  /** Ticks every 40 ms of beat (about the frame rate at 100 BPM) from beat from until to, collecting the applications. */
  private def ticks(s: BarSwitch, from: Double, to: Double, step: Double = 0.04): (BarSwitch, Vector[(Double, Selection)]) =
    var cur = s
    var applied = Vector.empty[(Double, Selection)]
    var b = from
    while b <= to + 1e-9 do
      val (n, a) = cur.tick(b)
      cur = n
      a.foreach(x => applied :+= (b -> x))
      b += step
    (cur, applied)

  test("bar boundaries are the multiples of 8 beats: after count 8 and before the next count 1") {
    BarSwitch.BarBeats shouldBe 8
    BarSwitch.bar(0.0) shouldBe 0
    BarSwitch.bar(7.999) shouldBe 0
    BarSwitch.bar(8.0) shouldBe 1
    BarSwitch.bar(-1.0) shouldBe -1
    BarSwitch.nextBoundary(3.2) shouldBe 8.0
    BarSwitch.nextBoundary(8.0) shouldBe 16.0
    BarSwitch.nextBoundary(-1.0) shouldBe 0.0
  }

  test("not playing: a change applies immediately and nothing is pending") {
    val s = BarSwitch(Base).choose(Other, NotPlaying)
    s.applied shouldBe Other
    s.pending shouldBe None
    s.shown shouldBe Other
  }

  test("playing: the change is pending, the old selection keeps dancing until the boundary") {
    val s = BarSwitch(Base, lastBeat = Some(2.0)).choose(Other, Playing)
    s.applied shouldBe Base
    s.pending shouldBe Some(Other)
    s.shown shouldBe Other // the dropdowns show the new value at once
    val (after, applied) = ticks(s, 2.04, 7.96)
    applied shouldBe empty
    after.applied shouldBe Base
    after.pending shouldBe Some(Other)
  }

  test("it is applied exactly when the beat reaches the next count 1 (beat 8), not before, and only once") {
    val s = BarSwitch(Base, lastBeat = Some(5.0)).choose(Other, Playing)
    val (end, applied) = ticks(s, 5.04, 17.0)
    applied.size shouldBe 1
    val (beat, sel) = applied.head
    sel shouldBe Other
    beat should be >= 8.0
    beat should be < 8.0 + 0.04 + 1e-9 // the first tick at or after beat 8
    end.applied shouldBe Other
    end.pending shouldBe None
    // a tick just below the boundary does nothing, the one on it applies
    val edge = BarSwitch(Base, lastBeat = Some(7.99)).choose(Other, Playing)
    edge.tick(7.999)._2 shouldBe None
    edge.tick(8.0)._2 shouldBe Some(Other)
  }

  test("several changes within one bar: the last one wins") {
    val s = BarSwitch(Base, lastBeat = Some(1.0))
      .choose(Other, Playing).choose(Third, Playing)
      .choose(Base.copy(timing = Timing.On2), Playing)
    s.pending shouldBe Some(Base.copy(timing = Timing.On2))
    val (_, applied) = ticks(s, 1.04, 8.5)
    applied.map(_._2) shouldBe Vector(Base.copy(timing = Timing.On2))
  }

  test("choosing the applied selection again cancels the pending change") {
    val s = BarSwitch(Base, lastBeat = Some(1.0)).choose(Other, Playing).choose(Base, Playing)
    s.pending shouldBe None
    s.shown shouldBe Base
    ticks(s, 1.04, 20.0)._2 shouldBe empty
  }

  test("changes of different dropdowns in one bar are combined, because every change carries all four values") {
    val s = BarSwitch(Base, lastBeat = Some(0.5))
    val step = s.choose(Base.copy(figure = "Cucaracha"), Playing)
    val both = step.choose(step.shown.copy(position = Some(Position.Open), handHold = HandHold.BothHands), Playing)
    both.pending shouldBe Some(Selection(Timing.On1, "Cucaracha", Some(Position.Open), HandHold.BothHands))
    ticks(both, 0.54, 8.2)._2.map(_._2) shouldBe Vector(Selection(Timing.On1, "Cucaracha", Some(Position.Open), HandHold.BothHands))
  }

  test("a change made right after a switch waits for the next boundary (one bar later)") {
    val s0 = BarSwitch(Base, lastBeat = Some(6.0)).choose(Other, Playing)
    val (s1, a1) = ticks(s0, 6.04, 9.0)
    a1.map(_._2) shouldBe Vector(Other)
    val s2 = s1.choose(Third, Playing)
    val (s3, a2) = ticks(s2, 9.04, 20.0)
    a2.size shouldBe 1
    a2.head._1 should be >= 16.0
    a2.head._1 should be < 16.05
    s3.applied shouldBe Third
  }

  test("On2: the boundary is the same beat (after the 8th count of the pattern), the timing itself can be what changes") {
    val on2 = Base.copy(timing = Timing.On2)
    // dancing On2 with a pending figure change: switched at beat 8k, not at a beat shifted by the timing
    val s = BarSwitch(on2, lastBeat = Some(9.0)).choose(on2.copy(figure = "Cucaracha"), Playing)
    val (_, applied) = ticks(s, 9.04, 20.0)
    applied.size shouldBe 1
    applied.head._1 should be >= 16.0
    applied.head._1 should be < 16.05
    // changing the timing On1 -> On2 while playing is deferred like any other dropdown
    val t = BarSwitch(Base, lastBeat = Some(3.0)).choose(on2, Playing)
    t.applied.timing shouldBe Timing.On1
    t.shown.timing shouldBe Timing.On2
    ticks(t, 3.04, 8.2)._2.map(_._2.timing) shouldBe Vector(Timing.On2)
  }

  test("a change during the lead-in (before beat 0) is applied at beat 0, the first count 1") {
    val s = BarSwitch(Base, lastBeat = Some(-1.0)).choose(Other, Playing)
    val (_, applied) = ticks(s, -0.96, 1.0)
    applied.size shouldBe 1
    applied.head._1 should be >= 0.0
    applied.head._1 should be < 0.05
  }

  test("a frame that skips several bars (hidden tab) applies the pending selection once") {
    val s = BarSwitch(Base, lastBeat = Some(3.0)).choose(Other, Playing)
    val (n, a) = s.tick(30.0)
    a shouldBe Some(Other)
    n.pending shouldBe None
    n.tick(30.04)._2 shouldBe None
  }

  test("Pause or Stop applies the pending selection at once; the next Play counts its first bar from scratch") {
    val s = BarSwitch(Base, lastBeat = Some(4.0)).choose(Other, Playing)
    val (p, flushed) = s.paused
    flushed shouldBe Some(Other)
    p.applied shouldBe Other
    p.pending shouldBe None
    p.paused._2 shouldBe None // nothing pending: nothing to apply
    p.started.lastBeat shouldBe None
    // after Play the first tick only records the beat (no boundary can be crossed before it)
    p.started.choose(Third, Playing).tick(25.0)._2 shouldBe None
  }

  test("ticks never change the beat or the clock: the switch only reads the beat, and beats keep their continuous times") {
    import salsa.engine.BeatClock
    var clock = BeatClock.start(140, 1.0, beat = 0)
    var sw    = BarSwitch(Base, lastBeat = None)
    var applications = Vector.empty[(Double, Double)] // (time, beat) of each application
    for i <- 0 until 700 do
      val now = 1.0 + i * 0.025
      if i == 100 then sw = sw.choose(Other, Playing)
      if i == 200 then clock = clock.withBpm(180, now) // a tempo change inside the bar changes nothing about the switch
      val beat = clock.beatAt(now)
      val (n, a) = sw.tick(beat)
      sw = n
      if a.isDefined then applications :+= (now -> beat)
    applications.size shouldBe 1
    val (t, b) = applications.head
    b should be >= 8.0
    t should be <= clock.timeOf(8.0) + 0.025 + 1e-9
    clock.bpm shouldBe 180 // the clock is only changed by the tempo change, never by the switch
  }

  test("unrelated state does not interfere: withApplied follows paths other than the dropdowns, pending is kept") {
    val s = BarSwitch(Base, lastBeat = Some(1.0)).choose(Other, Playing).withApplied(Base.copy(position = None))
    s.pending shouldBe Some(Other)
    s.applied.position shouldBe None
  }
