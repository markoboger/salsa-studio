package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.{BeatClock, Transport}
import Instrument.*

class MusicScheduleSpec extends AnyFunSuite with Matchers:
  private val oneBar = (c: BeatClock) => MusicSchedule.eventsBetweenBeats(c, 0, 8)

  test("son clave 2-3 lands on counts 2, 3, 5, 6-and and 8") {
    RhythmPatterns.clave.map(_.beat) shouldBe Vector(1.0, 2.0, 4.0, 5.5, 7.0)
  }

  test("every pattern stays on the eighth-note grid of the 8-count, and all eight instruments play") {
    RhythmPatterns.all.foreach(h => (h.step >= 0 && h.step < 16) shouldBe true)
    RhythmPatterns.all.map(_.instrument).toSet shouldBe Instrument.values.toSet
    RhythmPatterns.of(Bongos).size shouldBe 16
    RhythmPatterns.timbalesSteps shouldBe Vector(0, 2, 3, 5, 7, 8, 10, 12, 13, 15)
    RhythmPatterns.of(Bass).map(_.step) shouldBe Vector(3, 6, 11, 14)
    RhythmPatterns.of(Bass).flatMap(_.notes).map(RhythmPatterns.frequency).head shouldBe 65.406 +- 0.01
    RhythmPatterns.frequency(69) shouldBe 440.0
  }

  test("sample sounds exist for the percussion, timbales/bass/piano are synthesized") {
    RhythmPatterns.all.filter(h => Set(Clave, Conga, Cowbell, Guiro, Bongos).contains(h.instrument))
      .forall(_.sound.sampleFile.isDefined) shouldBe true
    RhythmPatterns.all.filter(h => Set(Timbales, Bass, Piano).contains(h.instrument))
      .forall(_.sound.sampleFile.isEmpty) shouldBe true
    Instrument.values.filter(!_.sampled).toSet shouldBe Set(Timbales, Bass, Piano)
  }

  for bpm <- Transport.BpmPresets do
    test(s"at ${bpm.toInt} BPM the clave hits sit exactly on their beats and eighths are 30/bpm s apart") {
      val c  = BeatClock.start(bpm, time = 5.0)
      val ev = oneBar(c)
      ev.filter(_.hit.instrument == Clave).map(_.time - 5.0).zip(Vector(1.0, 2.0, 4.0, 5.5, 7.0)).foreach { (t, b) =>
        t shouldBe (b * 60 / bpm) +- 1e-9
      }
      val bongo = ev.filter(_.hit.instrument == Bongos).map(_.time)
      bongo.sliding(2).foreach(p => (p(1) - p(0)) shouldBe (30.0 / bpm) +- 1e-9)
      ev.size shouldBe RhythmPatterns.all.size
      ev.filter(_.hit.instrument == Bass).head.durationAt(c) shouldBe (1.5 * 60 / bpm) +- 1e-9
    }

  test("the 8-count loops: beats 8..16 repeat beats 0..8, the lead-in beat -1 is count 8 of the bar before") {
    val c = BeatClock.start(140, 0)
    MusicSchedule.eventsBetweenBeats(c, 8, 16).map(_.hit) shouldBe MusicSchedule.eventsBetweenBeats(c, 0, 8).map(_.hit)
    MusicSchedule.eventsBetweenBeats(c, -1, 0).map(_.hit) shouldBe MusicSchedule.eventsBetweenBeats(c, 7, 8).map(_.hit)
  }

  test("consecutive look-ahead windows never repeat or skip a hit") {
    val c   = BeatClock.start(180, 0, beat = -1)
    var cur = MusicCursor()
    val got = (0 until 400).flatMap { i =>
      val (n, ev) = cur.pump(Some(c), now = i * 0.025); cur = n; ev
    }
    val want = MusicSchedule.eventsBetweenBeats(c, -1, c.beatAt(399 * 0.025 + MusicSchedule.LookAhead))
    got.map(e => (e.beat, e.hit)) shouldBe want.map(e => (e.beat, e.hit))
  }

  test("a tempo change while playing neither repeats nor skips a hit, and the beat does not jump") {
    for (from, to) <- Seq((100.0, 180.0), (180.0, 100.0), (140.0, 100.0)) do
      var clock = BeatClock.start(from, 0, beat = 0)
      var cur   = MusicCursor()
      val got = (0 until 600).flatMap { i =>
        val now = i * 0.025
        if i == 200 then clock = clock.withBpm(to, now)
        val (n, ev) = cur.pump(Some(clock), now); cur = n; ev
      }
      val beats = got.map(_.beat).distinct
      beats shouldBe (0 until beats.size).map(_ * 0.5).toVector
      // after the change the eighths are 30/to seconds apart
      val late = got.filter(_.hit.instrument == Bongos).map(_.time).filter(_ > 200 * 0.025 + 0.2)
      late.sliding(2).foreach(p => (p(1) - p(0)) shouldBe (30.0 / to) +- 1e-9)
  }

  test("paused (no clock): nothing is scheduled and the cursor is forgotten") {
    val c        = BeatClock.start(140, 0)
    val (run, _) = MusicCursor().pump(Some(c), 1.0)
    run.running shouldBe true
    val (paused, ev) = run.pump(None, 1.1)
    ev shouldBe empty
    paused.running shouldBe false
    paused.pump(None, 5.0)._2 shouldBe empty
  }

  test("after a seek, Play resumes the music from the new beat, starting at the clock's start time") {
    val (run, _)   = MusicCursor().pump(Some(BeatClock.start(140, 0, 0)), 1.0)
    val (stopped, _) = run.pump(None, 1.2)
    // beat button 6 (beat 5) then Play: the clock starts 80 ms after now
    val c          = BeatClock.start(140, 2.08, 5.0)
    val (_, ev)    = stopped.pump(Some(c), 2.0, lookAhead = 0.5)
    ev.head.beat shouldBe 5.0
    ev.head.time shouldBe 2.08 +- 1e-12
    ev.forall(_.time >= 2.08 - 1e-12) shouldBe true
    ev.map(_.beat).distinct shouldBe Vector(5.0, 5.5)
  }
