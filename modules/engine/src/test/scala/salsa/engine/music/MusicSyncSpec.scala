package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.{BeatClock, ClickCursor, ClickTrack, Transport}
import scala.util.Random

/** The music, the click and the count voice must be HEARD together: the same beats, once each, and the audible onset of
  * each sound on the click's, at 100/140/180 BPM and across tempo changes.
  */
class MusicSyncSpec extends AnyFunSuite with Matchers:
  private val SR = 44100.0

  /** Silence for lead seconds, then a decaying 800 Hz burst. */
  private def burst(lead: Double, peak: Double = 0.8): Array[Float] =
    val n = (SR * 0.3).toInt
    Array.tabulate(n) { i =>
      val t = i / SR - lead
      if t < 0 then 0f else (peak * math.exp(-t * 20) * math.sin(2 * math.Pi * 800 * t)).toFloat
    }

  /** A spoken word: low-level breath noise from 3 ms, a fricative (high-frequency noise) until fricative seconds, then a
    * 180 Hz vowel with its own 20 ms onset ramp.
    */
  private def word(fricative: Double, breath: Double = 0.02): Array[Float] =
    val rnd = new Random(7)
    val n   = (SR * 0.6).toInt
    var prev = 0.0
    Array.tabulate(n) { i =>
      val t     = i / SR
      val white = rnd.nextDouble() * 2 - 1
      val hf    = white - prev
      prev = white // first difference: high-pass noise
      val noise   = if t < 0.003 then 0.0 else if t < fricative then 0.25 * hf else 0.0
      val breathy = if t < 0.003 then 0.0 else breath * white
      val v = if t < fricative then 0.0
        else math.min(1.0, (t - fricative) / 0.02) * 0.6 * math.exp(-(t - fricative) * 4) * math.sin(2 * math.Pi * 180 * t)
      (noise + breathy + v).toFloat
    }

  test("audibleOnset: the first sample at 5% of the peak, i.e. the end of the leading silence") {
    for lead <- Seq(0.0, 0.0085, 0.0105, 0.03) do
      Onset.audibleOnset(burst(lead), SR) shouldBe lead +- 0.0003
    Onset.audibleOnset(Array.fill(100)(0f), SR) shouldBe 0.0
    Onset.audibleOnset(burst(0.009, peak = 0.1), SR) shouldBe 0.009 +- 0.0003 // independent of the level
  }

  test("beatPoint is the vowel, not the breath or the fricative: s + vowel, f + vowel and a vowel-initial word") {
    for fric <- Seq(0.0, 0.06, 0.11, 0.175) do
      val bp = Onset.beatPoint(word(fric), SR)
      bp should be >= fric - 0.002
      bp should be <= fric + 0.02 + 0.006 // within the vowel's own 20 ms onset ramp
    // the first-sample onset is fooled by the breath noise, the beat point is not
    Onset.audibleOnset(word(0.175), SR) should be < 0.02
    Onset.beatPoint(word(0.175), SR) should be > 0.17
    Onset.beatPoint(Array.fill(100)(0f), SR) shouldBe 0.0
  }

  test("placement puts every audible onset exactly on the click's: leading silence skipped, early sounds delayed") {
    for onset <- Seq(0.0, 0.0002, 0.0013, 0.0085, 0.0105, 0.0289, 0.06) do
      val p = Onset.placement(onset)
      p.delay should be >= 0.0
      p.offset should be >= 0.0
      p.audibleAt(5.0, onset) shouldBe (5.0 + Onset.ClickOnset) +- 1e-12
    Onset.placement(0.0105).offset shouldBe (0.0105 - Onset.ClickOnset) +- 1e-12 // cowbell: skip 9.2 ms
    Onset.placement(0.0002).delay shouldBe (Onset.ClickOnset - 0.0002) +- 1e-12   // conga: 1.1 ms later
  }

  test("every synthesized voice starts within 1.5 ms of the click's audible onset, and is aligned by the same rule") {
    for s <- Seq(Sound.TimbalesShell, Sound.BassTone, Sound.PianoTone) do
      val o = Onset.synthOnset(s).get
      math.abs(o - Onset.ClickOnset) should be < 0.0015
      Onset.placement(o).audibleAt(2.0, o) shouldBe (2.0 + Onset.ClickOnset) +- 1e-12
    Sound.samples.foreach(s => Onset.synthOnset(s) shouldBe None)
  }

  test("a word starts before its beat by its beat point, at most MaxVoiceAdvance; the beat point is heard with the click") {
    Onset.voiceStart(10.0, 0.110) shouldBe (10.0 + Onset.ClickOnset - 0.110) +- 1e-12
    Onset.voiceStart(10.0, 0.0) shouldBe (10.0 + Onset.ClickOnset) +- 1e-12
    Onset.voiceStart(10.0, 0.7) shouldBe (10.0 + Onset.ClickOnset - Onset.MaxVoiceAdvance) +- 1e-12
    Onset.MaxVoiceAdvance should be < MusicSchedule.LookAhead - 0.025 // a word can still be started in time
  }

  // ---- the three schedulers agree on every beat ----

  private case class Run(clicks: Vector[(Long, Double)], voice: Vector[(Long, Double)], bell: Vector[(Long, Double)])

  /** The word's start the player uses, for a count word with this beat point. */
  private val beatPoints = Vector(0.114, 0.150, 0.080, 0.118, 0.064, 0.108, 0.190, 0.022)

  /** Pump all three schedulers every 25 ms like the players do, with their Retime handling: at a tempo change every
    * sound that has not started is cancelled and scheduled again on the new clock. The tempo changes at the given
    * (time, bpm) points. Returns what finally sounds: (beat, audible time), a sound that is already late plays at once.
    */
  private def run(start: Double, bpm0: Double, startBeat: Double, changes: Seq[(Double, Double)], until: Double): Run =
    import Retime.Scheduled
    var clock = BeatClock.start(bpm0, start, startBeat)
    var last  = Option.empty[BeatClock]
    var cc    = ClickCursor()
    var vc    = VoiceCursor()
    var mc    = MusicCursor()
    val all   = CountVoice(enabled = (1 to 8).toSet, masterOn = true)
    var clicks = Vector.empty[(Scheduled, Double)] // (beat + start, audible time)
    var voice  = Vector.empty[(Scheduled, Double)]
    var bell   = Vector.empty[(Scheduled, Double)]
    val pending = changes.sortBy(_._1).toBuffer
    var now = start - 0.08
    def cancel(l: Vector[(Scheduled, Double)]): (Vector[(Scheduled, Double)], Vector[Scheduled]) =
      val gone = Retime.notStarted(l.map(_._1), now)
      (l.filterNot(e => gone.contains(e._1)), gone)
    while now < until do
      while pending.nonEmpty && pending.head._1 <= now do
        clock = clock.withBpm(pending.head._2, pending.head._1)
        pending.remove(0)
      if last.exists(_ != clock) then
        val (c1, gc) = cancel(clicks); clicks = c1; cc = cc.resume(Retime.resumeFrom(cc.scheduledUntil, gc))
        val (v1, gv) = cancel(voice);  voice = v1;  vc = vc.resume(Retime.resumeFrom(vc.scheduledUntil, gv))
        val (b1, gb) = cancel(bell);   bell = b1;   mc = mc.resume(Retime.resumeFrom(mc.scheduledUntil, gb))
      last = Some(clock)
      val (c2, cl) = cc.pump(clock, now)
      cc = c2
      clicks ++= cl.map(c => (Scheduled(c.beat.toDouble, math.max(c.time, now)), math.max(c.time, now)))
      val (v2, ve) = vc.pump(Some(clock), now, all)
      vc = v2
      voice ++= ve.map { e =>
        val st = Onset.voiceStart(e.time, beatPoints(e.count - 1))
        // started late (at Play): the word is entered at the point that keeps its beat point on the beat
        (Scheduled(e.beat.toDouble, math.max(st, now)), math.max(st + beatPoints(e.count - 1), now))
      }
      val (m2, me) = mc.pump(Some(clock), now)
      mc = m2
      bell ++= me.filter(e => e.hit.instrument == Instrument.Cowbell && e.hit.sound == Sound.BellOpen)
        .map(e => (Scheduled(e.beat, math.max(e.time, now)), math.max(e.time, now)))
      now += 0.025
    def out(l: Vector[(Scheduled, Double)]) = l.map((s, t) => (s.beat.toLong, t))
    Run(out(clicks), out(voice), out(bell))

  for bpm <- Transport.BpmPresets do
    test(s"at $bpm BPM click, count voice and band hit every beat once, at the same time") {
      val r = run(start = 4.0, bpm0 = bpm, startBeat = -1.0, changes = Nil, until = 4.0 + 20 * 60 / bpm)
      r.clicks.map(_._1) shouldBe r.clicks.map(_._1).distinct
      r.voice.map(_._1) shouldBe r.clicks.map(_._1) // the voice has all eight words enabled
      r.bell.map(_._1) shouldBe r.clicks.map(_._1)
      // the voice's vowel (beat point) is on the click's audible time, whatever the word
      r.clicks.map(_._2).zip(r.voice.map(_._2)).foreach((a, b) => (a + Onset.ClickOnset) shouldBe b +- 1e-9)
      r.clicks.map(_._2).zip(r.bell.map(_._2)).foreach((a, b) => a shouldBe b +- 1e-12)
      r.clicks.head._1 shouldBe -1L
      r.clicks.head._2 shouldBe 4.0 +- 1e-12
    }

  test("the AUDIBLE onsets coincide: click, measured cowbell/clave/conga/bongo/guiro, and each count word's vowel") {
    // onsets measured from the shipped files (first sample at 5% of the peak), in seconds, and voice beat points
    val measured = Map(Sound.BellOpen -> 0.0110, Sound.ClaveHit -> 0.0086, Sound.CongaOpen -> 0.0003,
      Sound.BongoHigh -> 0.0097, Sound.GuiroLong -> 0.0085, Sound.BellMuted -> 0.0089)
    for bpm <- Transport.BpmPresets do
      val r = run(start = 1.0, bpm0 = bpm, startBeat = 0.0, changes = Nil, until = 1.0 + 8 * 60 / bpm)
      r.clicks.foreach { (beat, t) =>
        val click = t + Onset.ClickOnset
        measured.foreach { (s, o) => Onset.placement(o).audibleAt(t, o) shouldBe click +- 1e-9 }
        val bp = beatPoints(ClickTrack.countOf(beat) - 1)
        (Onset.voiceStart(t, bp) + bp) shouldBe click +- 1e-9
      }
  }

  test("across a tempo change 180 -> 100 -> 140 every beat is scheduled exactly once, by all three, at the same times") {
    // change moments swept over a whole beat and more, so every phase of the look-ahead window is hit
    for offset <- 0 until 700 by 7 do
      val t1 = 3.0 + 0.001 * offset
      val r  = run(start = 1.0, bpm0 = 180, startBeat = 0.0, changes = Seq(t1 -> 100.0, (t1 + 3.7 + 0.001 * offset) -> 140.0), until = 12.0)
      val beats = r.clicks.map(_._1)
      withClue(s"change at $t1: ") {
        beats shouldBe beats.distinct
        beats shouldBe (beats.head to beats.last).toVector // no skipped beat
        r.voice.map(_._1) shouldBe beats
        r.bell.map(_._1) shouldBe beats
        // click and band hit are at the same time (the click's time is the beat time; both are late together if at all)
        r.bell.map(_._2).zip(r.clicks.map(_._2)).foreach((a, b) => a shouldBe b +- 1e-9)
        // the voice's vowel stays on the click, except for the word that was already half-spoken at the change
        r.voice.map(_._2).zip(r.clicks.map(_._2)).count((v, c) => math.abs(v - c - Onset.ClickOnset) > Onset.ClickOnset + 1e-9) should be <= 1
        // no seam: the spacing follows the tempo: at most 100 BPM's 0.6 s, plus the 25 ms a beat can be late when its
        // new time had already passed at the change; at least 180 BPM's 0.333 s minus the same 25 ms
        r.clicks.sliding(2).foreach(p => (p(1)._2 - p(0)._2) should (be >= 0.30 and be <= 0.63))
      }
  }

  test("time windows (the old click scheme) drop or double a click at a tempo change; beat windows never do") {
    // old scheme: scheduledUntil in seconds, clicks = ClickTrack.clicksBetween(clock, scheduledUntil, now + 0.12)
    def oldScheme(changeAt: Double, bpmAfter: Double): Vector[Long] =
      var clock = BeatClock.start(180, 0.0, 0.0)
      var until = 0.0
      var beats = Vector.empty[Long]
      var now   = 0.0
      var done  = false
      while now < 6.0 do
        if !done && now >= changeAt then
          clock = clock.withBpm(bpmAfter, changeAt)
          done = true
        val to = now + 0.12
        if to > until then
          beats ++= ClickTrack.clicksBetween(clock, until, to).map(_.beat)
          until = to
        now += 0.025
      beats
    val phases = (0 until 40).map(i => 2.0 + i * 0.0083)
    val broken = phases.flatMap(t => Seq(100.0, 220.0).map(b => oldScheme(t, b))).count(b => b != b.distinct || b != (b.head to b.last).toVector)
    broken should be > 0
    for t <- phases; after <- Seq(100.0, 220.0) do
      val b = run(1.0, 180, 0.0, Seq(t -> after), 8.0).clicks.map(_._1)
      b shouldBe (b.head to b.last).toVector
  }

  test("pause and play: scheduling restarts from the clock's start beat after a seek, with no click before it") {
    val c1 = BeatClock.start(140, 0.0, 0.0)
    val (_, e1) = ClickCursor().pump(c1, 0.0)
    e1.head.beat shouldBe 0L
    val c2 = BeatClock.start(140, 10.08, 5.0) // beat button 6, Play at t=10 (a fresh cursor: ClickPlayer.reset)
    val (_, e2) = ClickCursor().pump(c2, 10.0, lookAhead = 0.6)
    e2.map(_.beat) shouldBe Vector(5L, 6L)
    e2.head.time shouldBe 10.08 +- 1e-12
    val frac = BeatClock.start(100, 3.0, 2.4) // a fractional start beat: the next whole beat is the first click
    ClickCursor().pump(frac, 2.9, lookAhead = 1.0)._2.head.beat shouldBe 3L
  }

  test("the look-ahead covers the longest word advance with room for a late timer") {
    MusicSchedule.LookAhead shouldBe 0.25
    (MusicSchedule.LookAhead - Onset.MaxVoiceAdvance) should be >= 0.05 - 1e-9
  }
