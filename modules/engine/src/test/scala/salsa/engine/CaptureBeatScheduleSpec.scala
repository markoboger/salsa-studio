package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.*
import salsa.engine.music.{CountLanguage, Instrument, RhythmPatterns}

class CaptureBeatScheduleSpec extends AnyFunSuite with Matchers:
  private val clip     = MotionClip("gvhmr", "mocap/gvhmr.glb", durationSeconds = 339 / 29.97, fps = 29.97, source = CaptureSource.Gvhmr)
  private val captured = BasicStep.figure(Position.Closed).capturedFrom(clip, firstCountAt = 1.161, secondsPerCount = 0.3111)

  private def countTicks(p: CapturePlayback, from: Double, until: Double) =
    CaptureBeatSchedule.ticksBetween(p, from, until).filter(_.onCount)

  /** The count the animation shows just after a tick (the same CapturePlayback). */
  private def animatedCount(p: CapturePlayback, t: CaptureTick) = p.countAt(t.time + 1e-6)

  test("a full bar ticks every eighth and counts 1..8 on the counts, locked to the animated count") {
    val p     = CapturePlayback.start(captured, time = 0.0, bpm = Some(138.0))
    val ticks = CaptureBeatSchedule.ticksBetween(p, 0.0, 8.0)
    ticks.size shouldBe 16
    ticks.filter(_.onCount).map(_.figureCount) shouldBe (1 to 8)
    ticks.map(_.step) shouldBe (0 until 16)
    ticks.foreach(t => animatedCount(p, t) shouldBe t.figureCount)
    ticks.filter(_.onCount).map(_.time).zipWithIndex.foreach((t, i) => t shouldBe i * 60.0 / 138.0 +- 1e-9)
  }

  test("onCounts(5, 8) speaks 5, 6, 7, 8 and loops, with the clave of counts 5-8") {
    val p     = CapturePlayback.start(captured.onCounts(5, 8), time = 2.0, bpm = Some(160.0))
    val ticks = countTicks(p, 0.0, 12.0)
    ticks.map(_.figureCount) shouldBe Vector(5, 6, 7, 8, 5, 6, 7, 8, 5, 6, 7, 8)
    ticks.foreach(t => animatedCount(p, t) shouldBe t.figureCount)
    val clave = CaptureBeatSchedule.hits(CaptureBeatSchedule.ticksBetween(p, 0.0, 4.0)).filter(_.hit.instrument == Instrument.Clave)
    clave.map(_.tick.step) shouldBe RhythmPatterns.clave.map(_.step).filter(_ >= 8)
  }

  test("onCounts(1, 4) and once: four counts, then silence") {
    val p     = CapturePlayback.start(captured.onCounts(1, 4).once, time = 0.0)
    val ticks = CaptureBeatSchedule.ticksBetween(p, 0.0, 20.0)
    ticks.filter(_.onCount).map(_.figureCount) shouldBe Vector(1, 2, 3, 4)
    ticks.map(_.position).max shouldBe 3.5
  }

  test("onBar(2) changes the clip time, not the counts or the beat times") {
    val p1 = CapturePlayback.start(captured, time = 0.0, bpm = Some(138.0))
    val p2 = CapturePlayback.start(captured.onBar(2), time = 0.0, bpm = Some(138.0))
    countTicks(p2, 0.0, 8.0) shouldBe countTicks(p1, 0.0, 8.0)
    p2.clipTimeAt(0.0) shouldBe p1.clipTimeAt(0.0) + 8 * 0.3111 +- 1e-9
  }

  test("a phase offset shifts the counts: phaseShifted(2) starts on count 3; a half-count phase keeps ticks on the counts") {
    val p = CapturePlayback.start(captured.phaseShifted(2.0), time = 0.0)
    countTicks(p, 0.0, 3.0).map(_.figureCount) shouldBe Vector(3, 4, 5)
    val half = CapturePlayback.start(captured.phaseShifted(0.5), time = 0.0)
    val ticks = countTicks(half, 0.0, 4.0)
    ticks.map(_.figureCount) shouldBe Vector(2, 3, 4, 5)
    ticks.head.position shouldBe 0.5
    ticks.foreach(t => animatedCount(half, t) shouldBe t.figureCount)
  }

  test("BPM scaling: 110, 138 and 160 bpm give the same counts at times scaled by the tempo") {
    for bpm <- Seq(110.0, 138.0, 160.0) do
      val p     = CapturePlayback.start(captured.onCounts(5, 8), time = 0.0, bpm = Some(bpm))
      val ticks = countTicks(p, 0.0, 8.0)
      ticks.map(_.figureCount) shouldBe Vector(5, 6, 7, 8, 5, 6, 7, 8)
      ticks.map(_.time).zipWithIndex.foreach((t, i) => t shouldBe i * 60.0 / bpm +- 1e-9)
      ticks.foreach(t => animatedCount(p, t) shouldBe t.figureCount)
  }

  test("the cursor schedules every count exactly once with zero drift across tempo changes") {
    var p      = CapturePlayback.start(captured.onCounts(5, 8), time = 0.0, bpm = Some(138.0))
    var cursor = CaptureAudioCursor()
    val all    = Vector.newBuilder[(CaptureTick, Int)]
    var now    = 0.0
    while now < 12.0 do
      if math.abs(now - 3.0) < 1e-9 then p = p.withBpm(110.0, now)
      if math.abs(now - 6.0) < 1e-9 then p = p.withBpm(160.0, now)
      val (next, ticks) = cursor.pump(Some(p), now)
      cursor = next
      ticks.foreach(t => all += t -> animatedCount(p, t))
      now = BigDecimal(now + 0.05).setScale(2, BigDecimal.RoundingMode.HALF_UP).toDouble
    val scheduled = all.result()
    val positions = scheduled.map(_._1.position)
    positions shouldBe positions.distinct
    positions shouldBe positions.indices.map(_ * 0.5)
    scheduled.foreach((t, shown) => shown shouldBe t.figureCount)
    scheduled.filter(_._1.onCount).map(_._1.figureCount).take(8) shouldBe Vector(5, 6, 7, 8, 5, 6, 7, 8)
  }

  test("paused (no playback) schedules nothing; the voice speaks the figure counts in the chosen language") {
    CaptureAudioCursor(Some(3.0)).pump(None, 10.0) shouldBe (CaptureAudioCursor(None), Vector.empty)
    val p     = CapturePlayback.start(captured.onCounts(5, 8), time = 0.0)
    val voice = CaptureBeatSchedule.voice(CaptureBeatSchedule.ticksBetween(p, 0.0, 4.0), CountLanguage.Spanish)
    voice.map(_.count) shouldBe Vector(5, 6, 7, 8)
    voice.map(e => e.language.clipPath(e.count)) shouldBe (5 to 8).map(c => s"count-es/count-${c}.wav")
  }

  test("resume continues at a position, timeOfPosition inverts countPositionAt") {
    val p = CapturePlayback.resume(captured, bpm = 120.0, position = 3.0, time = 10.0)
    p.countAt(10.0) shouldBe 4
    p.timeOfPosition(5.0) shouldBe 11.0
    p.countPositionAt(p.timeOfPosition(6.25)) shouldBe 6.25 +- 1e-9
  }

  test("metronome clicks on a capture: one per count, on the counts only, at the same times as the spoken counts") {
    val p      = CapturePlayback.start(captured, time = 0.0, bpm = Some(138.0))
    val ticks  = CaptureBeatSchedule.ticksBetween(p, 0.0, 8.0)
    val clicks = CaptureBeatSchedule.clicks(ticks)
    val voice  = CaptureBeatSchedule.voice(ticks)
    clicks.size shouldBe 8
    clicks.map(_.count) shouldBe (1 to 8)
    clicks.map(_.time) shouldBe voice.map(_.time)
    clicks.map(_.beat) shouldBe voice.map(_.beat)
    clicks.foreach(c => p.countAt(c.time + 1e-6) shouldBe c.count)
    clicks.map(_.time).zipWithIndex.foreach((t, i) => t shouldBe i * 60.0 / 138.0 +- 1e-9)
  }

  test("capture clicks are accented on 1 and 5 and soft on 4 and 8, normal otherwise") {
    val p      = CapturePlayback.start(captured, time = 0.0, bpm = Some(160.0))
    val clicks = CaptureBeatSchedule.clicks(CaptureBeatSchedule.ticksBetween(p, 0.0, 16.0))
    clicks.map(_.count) shouldBe (1 to 8) ++ (1 to 8)
    clicks.map(_.level) shouldBe clicks.map(c => ClickLevel.ofCount(c.count))
    clicks.filter(c => c.count == 1 || c.count == 5).map(_.level).distinct shouldBe Vector(ClickLevel.Accent)
    clicks.filter(c => c.count == 4 || c.count == 8).map(_.level).distinct shouldBe Vector(ClickLevel.Soft)
    clicks.filter(c => Set(2, 3, 6, 7).contains(c.count)).map(_.level).distinct shouldBe Vector(ClickLevel.Normal)
    clicks.map(_.accent) shouldBe clicks.map(c => c.count == 1 || c.count == 5)
    ClickLevel.AccentSound.peak should be > ClickLevel.NormalSound.peak
    ClickLevel.NormalSound.peak should be > ClickLevel.SoftSound.peak
  }

  test("capture clicks follow the count range, once and the phase offset like the count voice") {
    val r     = CapturePlayback.start(captured.onCounts(5, 8), time = 2.0, bpm = Some(160.0))
    val rt    = CaptureBeatSchedule.ticksBetween(r, 0.0, 12.0)
    val rc    = CaptureBeatSchedule.clicks(rt)
    rc.map(_.count) shouldBe Vector(5, 6, 7, 8, 5, 6, 7, 8, 5, 6, 7, 8)
    rc.map(_.time) shouldBe CaptureBeatSchedule.voice(rt).map(_.time)
    rc.map(_.level) shouldBe Vector(ClickLevel.Accent, ClickLevel.Normal, ClickLevel.Normal, ClickLevel.Soft,
      ClickLevel.Accent, ClickLevel.Normal, ClickLevel.Normal, ClickLevel.Soft,
      ClickLevel.Accent, ClickLevel.Normal, ClickLevel.Normal, ClickLevel.Soft)

    val once = CapturePlayback.start(captured.onCounts(1, 4).once, time = 0.0)
    CaptureBeatSchedule.clicks(CaptureBeatSchedule.ticksBetween(once, 0.0, 20.0)).map(_.count) shouldBe Vector(1, 2, 3, 4)

    val ph  = CapturePlayback.start(captured.phaseShifted(2.0), time = 0.0)
    val pht = CaptureBeatSchedule.ticksBetween(ph, 0.0, 3.0)
    CaptureBeatSchedule.clicks(pht).map(_.count) shouldBe Vector(3, 4, 5)
    CaptureBeatSchedule.clicks(pht).map(_.time) shouldBe CaptureBeatSchedule.voice(pht).map(_.time)
  }

  test("the cursor schedules every capture click exactly once, locked to the animated count, across tempo changes") {
    var p      = CapturePlayback.start(captured, time = 0.0, bpm = Some(138.0))
    var cursor = CaptureAudioCursor()
    val all    = Vector.newBuilder[(Click, Int)]
    var now    = 0.0
    while now < 12.0 do
      if math.abs(now - 3.0) < 1e-9 then p = p.withBpm(180.0, now)
      if math.abs(now - 6.0) < 1e-9 then p = p.withBpm(220.0, now)
      val (next, ticks) = cursor.pump(Some(p), now)
      cursor = next
      CaptureBeatSchedule.clicks(ticks).foreach(c => all += c -> p.countAt(c.time + 1e-6))
      now = BigDecimal(now + 0.025).setScale(3, BigDecimal.RoundingMode.HALF_UP).toDouble
    val scheduled = all.result()
    scheduled.map(_._1.beat) shouldBe scheduled.map(_._1.beat).distinct
    scheduled.foreach((c, shown) => shown shouldBe c.count)
    scheduled.map(_._1.count).take(16) shouldBe (1 to 8) ++ (1 to 8)
    scheduled.map(_._1.time) shouldBe scheduled.map(_._1.time).sorted
    CaptureBeatSchedule.clicks(CaptureAudioCursor(Some(3.0)).pump(None, 10.0)._2) shouldBe Vector.empty
  }
