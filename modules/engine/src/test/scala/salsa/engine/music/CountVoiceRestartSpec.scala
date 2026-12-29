package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.{BeatClock, ClickTrack}

/** The count voice counts continuously with the transport beat: a Play, also after a Pause, a Stop or a seek, speaks the
  * count of the beat the clock starts on (not always count 1), on the same time as the click and the band. Nothing of
  * the previous run is carried over (a run number marks each Play; a tempo change keeps its run and continues).
  */
class CountVoiceRestartSpec extends AnyFunSuite with Matchers:
  private val Step = 0.025
  private val AllCounts = CountVoice(enabled = (1 to 8).toSet, masterOn = true)

  private def play(cur: VoiceCursor, clock: BeatClock, startPump: Int, pumps: Int, run: Long, voice: CountVoice)
      : (VoiceCursor, Vector[VoiceEvent]) =
    (startPump until startPump + pumps).foldLeft((cur, Vector.empty[VoiceEvent])) { case ((c, acc), i) =>
      val (n, ev) = c.pump(Some(clock), i * Step, voice, playRun = run)
      (n, acc ++ ev)
    }

  test("the voice follows the beat clock: every word's count is the count of its beat and sits on the click's time") {
    val clock = BeatClock.start(140, time = 1.0, beat = 0)
    val (_, ev) = play(VoiceCursor(), clock, 0, 400, 0, AllCounts)
    ev.foreach { e =>
      e.count shouldBe ClickTrack.countOf(e.beat)
      e.time shouldBe clock.timeOf(e.beat.toDouble) +- 1e-9
    }
    ev.map(_.count).take(10) shouldBe Vector(1, 2, 3, 4, 5, 6, 7, 8, 1, 2)
  }

  test("Pause mid-bar and Play: the voice continues with the count of the beat it resumes on, not at count 1") {
    val first = BeatClock.start(120, time = 0.5, beat = 0)
    val (cur1, ev1) = play(VoiceCursor(), first, 0, 200, 0, AllCounts)
    // paused on the beat on screen, 3.0 (count 4); the pause is seen by a pump
    val (cur2, none) = cur1.pump(None, 5.0, AllCounts, playRun = 0)
    none shouldBe empty
    val resume = BeatClock.start(120, time = 6.0, beat = 3.0)
    val (_, ev2) = play(cur2, resume, 240, 160, 0, AllCounts)
    ev2.head.beat shouldBe 3
    ev2.head.count shouldBe 4
    ev2.head.time shouldBe 6.0 +- 1e-12
    ev2.take(5).map(_.count) shouldBe Vector(4, 5, 6, 7, 8)
    ev2.map(_.beat) shouldBe ev2.map(_.beat).distinct
    ev1.nonEmpty shouldBe true
  }

  test("Pause in the middle of a beat: the resumed voice speaks the next beat (the one the click plays), once") {
    val first = BeatClock.start(100, time = 0.5, beat = 0)
    val (cur1, _) = play(VoiceCursor(), first, 0, 100, 0, AllCounts)
    val (cur2, _) = cur1.pump(None, 3.0, AllCounts, playRun = 0)
    val resume = BeatClock.start(100, time = 4.0, beat = 4.4) // resumed on beat 4.4
    val (_, ev) = play(cur2, resume, 160, 80, 0, AllCounts)
    ev.head.beat shouldBe 5
    ev.head.count shouldBe 6
    ev.head.time shouldBe resume.timeOf(5.0) +- 1e-12
    ClickTrack.clicksBetweenBeats(resume, 4.4, 5.2).head.count shouldBe 6
  }

  test("a Stop to the start (beat 0) and Play: the voice is at the music start, count 1 on its time") {
    val first = BeatClock.start(140, time = 1.0, beat = 0)
    val (cur1, _) = play(VoiceCursor(), first, 0, 400, 0, CountVoice.Default.copy(masterOn = true))
    val second = BeatClock.start(140, time = 10.2, beat = 0)
    val (_, ev2) = play(cur1, second, 408, 100, 1, CountVoice.Default.copy(masterOn = true))
    ev2.head.count shouldBe 1
    ev2.head.beat shouldBe 0
    ev2.head.time shouldBe 10.2 +- 1e-12
  }

  test("a new Play after a Pause that no pump saw (a new run number) carries nothing over and follows the new clock") {
    val first = BeatClock.start(160, time = 0.5, beat = 0)
    val (cur1, _) = play(VoiceCursor(), first, 0, 300, 0, AllCounts)
    val resumed = BeatClock.start(160, time = 8.0, beat = 21.0) // another beat: a seek
    val (_, ev) = play(cur1, resumed, 320, 80, 1, AllCounts)
    ev.head.beat shouldBe 21
    ev.head.count shouldBe ClickTrack.countOf(21) // count 6
    ev.map(_.beat).min shouldBe 21
  }

  test("a tempo change keeps its run: the schedule continues, no beat repeated or skipped") {
    val first = BeatClock.start(140, time = 1.0, beat = 0)
    val (cur1, ev1) = play(VoiceCursor(), first, 0, 400, 0, AllCounts)
    val (_, ev2) = play(cur1, first.withBpm(160, 10.0), 400, 80, 0, AllCounts)
    val beats = (ev1 ++ ev2).map(_.beat)
    beats shouldBe beats.distinct
    beats shouldBe beats.sorted
    beats.sliding(2).foreach(p => if p.size == 2 then (p(1) - p(0)) shouldBe 1L)
  }

  test("switching the language while the voice runs keeps the count continuous") {
    var cur = VoiceCursor()
    val clock = BeatClock.start(140, time = 0.0, beat = 0)
    val got = (0 until 600).toVector.flatMap { i =>
      val lang = if i < 300 then CountLanguage.German else CountLanguage.Spanish
      val (n, ev) = cur.pump(Some(clock), i * Step, AllCounts.withLanguage(lang), playRun = 0)
      cur = n
      ev
    }
    got.map(_.count).sliding(2).foreach(p => if p.size == 2 then p(1) shouldBe (p(0) % 8 + 1))
    got.map(_.language).distinct shouldBe Vector(CountLanguage.German, CountLanguage.Spanish)
  }
