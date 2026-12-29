package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.{BeatClock, ClickTrack, Transport}

class CountVoiceSpec extends AnyFunSuite with Matchers:
  test("defaults: counts 4 and 8 off, 1, 2, 3, 5, 6, 7 selected, master off") {
    val v = CountVoice.Default
    (1 to 8).map(v.isEnabled) shouldBe Vector(true, true, true, false, true, true, true, false)
    v.masterOn shouldBe false
    v.masterGain shouldBe 0.0
    (1 to 8).filter(v.speaks) shouldBe empty
    (1 to 8).filter(v.toggleMaster.speaks) shouldBe Vector(1, 2, 3, 5, 6, 7)
    CountVoice.Words shouldBe Vector("eins", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht")
  }

  test("each count toggles on its own; combinations 1,3,5,7 and 1,5") {
    val odd = CountVoice.Default.copy(masterOn = true).toggleCount(2).toggleCount(6)
    (1 to 8).filter(odd.speaks) shouldBe Vector(1, 3, 5, 7)
    val oneFive = (2 to 8).foldLeft(CountVoice(enabled = (1 to 8).toSet, masterOn = true))((v, c) => if c == 5 then v else v.toggleCount(c))
    (1 to 8).filter(oneFive.speaks) shouldBe Vector(1, 5)
    CountVoice.Default.toggleCount(4).isEnabled(4) shouldBe true
    CountVoice.Default.toggleCount(8).toggleCount(8).isEnabled(8) shouldBe false
    an[IllegalArgumentException] should be thrownBy CountVoice.Default.toggleCount(9)
  }

  test("the master switches the whole voice off and on without changing the count toggles") {
    val on = CountVoice.Default.toggleMaster
    on.masterOn shouldBe true
    on.masterGain shouldBe 1.0
    val off = on.toggleMaster
    off.masterOn shouldBe false
    off.masterGain shouldBe 0.0
    (1 to 8).exists(off.speaks) shouldBe false
    off.enabled shouldBe CountVoice.DefaultEnabled
    off shouldBe CountVoice.Default
    off.toggleMaster shouldBe on
  }

  for bpm <- Transport.BpmPresets do
    test(s"at ${bpm.toInt} BPM the spoken counts land exactly on the click times of the enabled beats") {
      val c      = BeatClock.start(bpm, time = 3.0, beat = 0)
      val clicks = ClickTrack.clicksBetween(c, 3.0, 3.0 + 16 * 60 / bpm)
      val spoken = CountVoiceSchedule.eventsBetween(c, 3.0, 3.0 + 16 * 60 / bpm, CountVoice.Default.copy(masterOn = true))
      spoken.map(_.count) shouldBe Vector(1, 2, 3, 5, 6, 7, 1, 2, 3, 5, 6, 7)
      spoken.foreach(e => clicks.find(_.beat == e.beat).map(_.time) shouldBe Some(e.time))
      spoken.head.time shouldBe 3.0 +- 1e-12
    }

  test("the lead-in beat -1 is count 8 (off by default); all counts on speaks every beat") {
    val c = BeatClock.start(140, 1.0, beat = -1) // beat -1 is at time 1.0
    CountVoiceSchedule.eventsBetween(c, 1.0, 10.0, CountVoice.Default.copy(masterOn = true)).map(_.count).head shouldBe 1
    CountVoiceSchedule.eventsBetween(c, 1.0, 10.0, CountVoice(enabled = (1 to 8).toSet, masterOn = true)).map(_.count).take(3) shouldBe Vector(8, 1, 2)
  }

  test("consecutive windows never repeat or skip a spoken count, also across a tempo change") {
    var clock = BeatClock.start(100, 0.0, beat = -1)
    var cur   = VoiceCursor()
    val got = (0 until 800).flatMap { i =>
      val now = i * 0.025
      if i == 300 then clock = clock.withBpm(180, now)
      if i == 500 then clock = clock.withBpm(140, now)
      val (n, ev) = cur.pump(Some(clock), now, CountVoice.Default.copy(masterOn = true)); cur = n; ev
    }
    got.map(_.beat) shouldBe got.map(_.beat).distinct
    got.map(_.beat) shouldBe got.map(_.beat).sorted
    got.sliding(2).foreach(p => (p(1).beat - p(0).beat) should be <= 2L)
  }

  test("paused: nothing is scheduled; Play after a seek starts at the clock's start time from the new beat") {
    val (run, _) = VoiceCursor().pump(Some(BeatClock.start(140, 0.0, 0)), 1.0, CountVoice.Default.copy(masterOn = true))
    val (paused, ev) = run.pump(None, 1.1, CountVoice.Default.copy(masterOn = true))
    ev shouldBe empty
    paused.running shouldBe false
    val c = BeatClock.start(140, 2.08, 5.0) // beat button 6 (count 6, beat 5), Play
    val (_, ev2) = paused.pump(Some(c), 2.0, CountVoice.Default.copy(masterOn = true), lookAhead = 0.6)
    ev2.map(_.count) shouldBe Vector(6, 7)
    ev2.head.time shouldBe 2.08 +- 1e-12
  }
