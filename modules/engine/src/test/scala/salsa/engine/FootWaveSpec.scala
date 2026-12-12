package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*

/** The foot wave: which foot of which dancer ripples on which count (always one single wave), and how the ripple
  * runs in beats, in seconds at the three tempos, paused on a beat, scrubbed and across the loop.
  */
class FootWaveSpec extends AnyFunSuite with Matchers:
  private def timeline(timing: Timing = Timing.On1) = Timeline.compileOrThrow(BasicStep.figure(Position.Closed), timing)
  private val on1 = timeline()
  private val eps = 1e-9

  private def leaderEvents(t: Timeline = on1) = FootWave.events(t).filter(_.dancer == Dancer.Leader)

  test("events: waves on counts 1, 2, 3, 5, 6, 7 only; none on the pauses 4 and 8") {
    leaderEvents().map(_.count) shouldBe Vector(1, 2, 3, 5, 6, 7)
    FootWave.events(on1).map(_.landingBeat).distinct shouldBe Vector(0, 1, 2, 4, 5, 6)
  }

  test("events: count n lands on beat n-1 (the timeline's frame index)") {
    FootWave.events(on1).foreach(e => e.landingBeat shouldBe e.count - 1)
  }

  test("no double waves: one single wave per dancer and count, and an active wave has a single ripple progress") {
    val ev = FootWave.events(on1)
    ev.map(e => (e.dancer, e.count)).distinct.size shouldBe ev.size // a rock step and a step never share a count
    ev.size shouldBe 12
    for b <- (0 until 800).map(_ / 100.0) do
      FootWave.active(on1, b).map(w => (w.event.dancer, w.event.foot)).distinct.size shouldBe FootWave.active(on1, b).size
      all(FootWave.active(on1, b).map(w => w.progress)) should (be >= 0.0 and be < 1.0)
    // counts 1 and 5 (formerly double) are single waves of the same length as the others
    FootWave.durationBeats shouldBe 1.0
    FootWave.active(on1, 0.75).find(w => w.event.dancer == Dancer.Leader && w.event.count == 1).get.progress shouldBe 0.75 +- eps
    FootWave.active(on1, 1.0 + 1e-3).exists(_.event.count == 1) shouldBe false
    FootWave.active(on1, 5.0 + 1e-3).exists(_.event.count == 5) shouldBe false
  }

  test("events: the weight changes (rock steps) of the BasicStep are counts 2 and 6, derived from the timeline; 1, 3, 5, 7 are steps") {
    leaderEvents().filter(_.source == WaveSource.WeightChange).map(_.count) shouldBe Vector(2, 6)
    leaderEvents().filter(_.source == WaveSource.Step).map(_.count) shouldBe Vector(1, 3, 5, 7)
    // not 2, 5, 7: 5 and 7 are real steps (R back, R forward)
    leaderEvents().find(_.count == 5).get.source shouldBe WaveSource.Step
    leaderEvents().find(_.count == 7).get.source shouldBe WaveSource.Step
  }

  test("events: the leader's feet are L, R, L, R, L, R on counts 1, 2, 3, 5, 6, 7") {
    leaderEvents().map(_.foot) shouldBe Vector(Foot.Left, Foot.Right, Foot.Left, Foot.Right, Foot.Left, Foot.Right)
  }

  test("events: the follower mirrors the leader (opposite foot) with the same sources") {
    val follower = FootWave.events(on1).filter(_.dancer == Dancer.Follower)
    follower.map(_.count) shouldBe leaderEvents().map(_.count)
    follower.map(_.source) shouldBe leaderEvents().map(_.source)
    follower.map(_.foot) shouldBe leaderEvents().map(_.foot.other)
  }

  test("events: with On2 the same figure counts keep their waves, one beat later") {
    val ev = leaderEvents(timeline(Timing.On2))
    ev.map(_.count) shouldBe Vector(1, 2, 3, 5, 6, 7)
    ev.map(_.landingBeat) shouldBe Vector(1, 2, 3, 5, 6, 7)
    ev.filter(_.source == WaveSource.WeightChange).map(_.count) shouldBe Vector(2, 6)
  }

  test("a wave starts on the landing beat: progress 0 on the exact count") {
    val w = FootWave.active(on1, 0.0)
    w.map(x => (x.event.dancer, x.event.foot)) shouldBe Vector((Dancer.Leader, Foot.Left), (Dancer.Follower, Foot.Right))
    all(w.map(_.progress)) shouldBe 0.0
    FootWave.active(on1, 1.0).map(_.event.count).distinct shouldBe Vector(2) // count 1's wave is over after one beat
    FootWave.active(on1, 3.0) shouldBe empty // count 4: nothing lands, and the count-3 wave is over
  }

  test("a wave: progress = beats since landing, gone after one beat") {
    val w = FootWave.active(on1, 2.4).find(_.event.dancer == Dancer.Leader).get // count 3, landed at beat 2
    w.progress shouldBe 0.4 +- 1e-12
    FootWave.active(on1, 3.0 - 1e-4).nonEmpty shouldBe true
    FootWave.active(on1, 3.0) shouldBe empty
  }

  test("waves of consecutive counts overlap on different feet but never two waves on one foot") {
    FootWave.active(on1, 1.25).map(x => (x.event.count, x.event.foot)).filter(_._2 == Foot.Right).map(_._1).distinct shouldBe Vector(2)
    val all8 = FootWave.events(on1)
    for d <- Dancer.values; f <- Foot.values do
      val landings = all8.filter(e => e.dancer == d && e.foot == f).map(_.landingBeat)
      val gaps     = landings.zip(landings.tail :+ (landings.head + on1.beats)).map((a, b) => b - a)
      all(gaps.map(_.toDouble)) should be >= FootWave.durationBeats
  }

  for bpm <- Seq(100.0, 140.0, 180.0) do
    test(s"at $bpm BPM the wave runs in beats: it lasts 60/bpm seconds") {
      val clock   = BeatClock.start(bpm, 10.0, 0.0)
      val landing = clock.timeOf(2.0) // count 3
      FootWave.durationSeconds(bpm) shouldBe 60.0 / bpm +- eps
      def leaderWave(time: Double, count: Int = 3) =
        FootWave.active(on1, clock.beatAt(time)).find(w => w.event.dancer == Dancer.Leader && w.event.count == count)
      leaderWave(landing).get.progress shouldBe 0.0 +- 1e-6
      leaderWave(landing + 0.25 * 60.0 / bpm).get.progress shouldBe 0.25 +- 1e-9
      leaderWave(landing + 0.999 * 60.0 / bpm).nonEmpty shouldBe true
      leaderWave(landing + 1.001 * 60.0 / bpm) shouldBe None
      val l5 = clock.timeOf(4.0) // count 5 is a single wave too
      leaderWave(l5 + 0.9 * 60.0 / bpm, 5).nonEmpty shouldBe true
      leaderWave(l5 + 1.01 * 60.0 / bpm, 5) shouldBe None
    }

  test("a clock that reads a hair before a whole beat still shows the new wave starting (float rounding)") {
    val w = FootWave.active(on1, 2.0 - 1e-12).find(_.event.dancer == Dancer.Leader).get
    w.event.count shouldBe 3
    w.progress shouldBe 0.0
    FootWave.active(on1, 2.0 - 1e-3).find(_.event.count == 3) shouldBe None // really before the landing
  }

  test("paused or scrubbed: the state is a pure function of the beat, hundredths included") {
    for b <- Seq(0.0, 0.01, 0.37, 1.0, 2.55, 4.99, 5.0, 7.0, 7.99) do
      FootWave.active(on1, b) shouldBe FootWave.active(on1, b)
    val a = FootWave.active(on1, 4.25)
    FootWave.active(on1, 6.0); FootWave.active(on1, 1.0)
    FootWave.active(on1, 4.25) shouldBe a
    a.find(_.event.dancer == Dancer.Leader).get.event.count shouldBe 5
  }

  test("progress grows monotonically while a wave runs, from 0 to below 1") {
    val ph = (0 until 100).flatMap(i => FootWave.active(on1, 4.0 + i / 100.0).find(w => w.event.dancer == Dancer.Leader && w.event.count == 5).map(_.progress))
    ph.size shouldBe 100
    ph.zip(ph.tail).foreach((a, b) => a should be < b)
    ph.head shouldBe 0.0
    ph.last should be < 1.0
  }

  test("the loop repeats: beat 8 is beat 0 (waves of the next 8-count), and negative beats wrap") {
    FootWave.active(on1, 8.25).map(w => (w.event, w.progress)) shouldBe FootWave.active(on1, 0.25).map(w => (w.event, w.progress))
    FootWave.active(on1, 16.75).map(w => (w.event, w.progress)) shouldBe FootWave.active(on1, 0.75).map(w => (w.event, w.progress))
    FootWave.active(on1, 8.0).head.landedAt shouldBe 8.0
    FootWave.active(on1, 7.5) shouldBe empty // count 8 is a pause; the count-7 wave is over
  }

  test("from/until: nothing before the dance starts (lead-in beats) and no landing at or after the ending beat") {
    FootWave.active(on1, -0.5) shouldBe empty
    val on2 = timeline(Timing.On2)
    FootWave.active(on2, -0.5).nonEmpty shouldBe true // frame 7 holds count 7 on On2
    FootWave.active(on2, -0.5, from = 0.0) shouldBe empty
    FootWave.active(on1, 4.5, until = 4.0) shouldBe empty
    FootWave.active(on1, 4.5, until = 5.0).nonEmpty shouldBe true
  }

  test("ripple look: grows from the start radius to the end radius and fades to nothing; the rock wave is fainter") {
    Ripple.radius(0.0) shouldBe Ripple.StartRadius
    Ripple.radius(1.0) shouldBe Ripple.EndRadius +- eps
    val radii = (0 to 20).map(i => Ripple.radius(i / 20.0))
    radii.zip(radii.tail).foreach((a, b) => a should be < b)
    Ripple.opacity(0.0) shouldBe Ripple.MaxOpacity
    Ripple.opacity(1.0) shouldBe 0.0 +- eps
    val ops = (0 to 20).map(i => Ripple.opacity(i / 20.0))
    ops.zip(ops.tail).foreach((a, b) => a should be > b)
    Ripple.opacity(0.3, WaveSource.WeightChange) should be < Ripple.opacity(0.3, WaveSource.Step)
    Ripple.MaxOpacity should be <= 0.6
    Ripple.EndRadius should be <= FootModel.Length
    Ripple.radius(-1) shouldBe Ripple.StartRadius
    Ripple.opacity(2.0) shouldBe 0.0
  }
