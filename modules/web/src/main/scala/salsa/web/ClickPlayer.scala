package salsa.web

import org.scalajs.dom
import salsa.dsl.CapturedFigure
import salsa.engine.{BeatClock, CaptureAudioCursor, CaptureBeatSchedule, CapturePlayback, Click, ClickCursor}
import salsa.engine.music.{MusicSchedule, Retime}
import scala.collection.mutable
import scala.scalajs.js

/** Oscillator click track on the Web Audio clock. The AudioContext is created on the first user gesture. */
final class ClickPlayer:
  private var ctx: Option[dom.AudioContext] = None
  private var cursor: ClickCursor          = ClickCursor()
  /** Clicks scheduled but not yet sounded (oscillator, beat and start time), so Pause and a tempo change can still
    * cancel them.
    */
  private val pending = mutable.ArrayBuffer.empty[(dom.OscillatorNode, Retime.Scheduled)]
  private var lastClock: Option[BeatClock] = None
  /** Capture mode: the clicks follow the captured figure's count clock (range, bar, once, phase), like band and voice. */
  private var captureCursor: CaptureAudioCursor   = CaptureAudioCursor()
  private var lastCapture: Option[CapturedFigure] = None
  private var captureMode                         = false
  /** Debug log of scheduled clicks: (count, beat, time, level, capture). */
  val scheduled = mutable.ArrayBuffer.empty[js.Dictionary[js.Any]]
  /** The same look-ahead as the band and the count voice (MusicSchedule.LookAhead), so all three agree on every beat. */
  val LookAhead: Double                     = MusicSchedule.LookAhead

  def context: dom.AudioContext =
    ctx.getOrElse { val c = dom.AudioContext(); ctx = Some(c); c }

  def now: Double = ctx.fold(0.0)(_.currentTime)
  def started: Boolean = ctx.isDefined

  /** A new Play: scheduling restarts at the clock's start beat (from, the start time, is no longer needed). */
  def reset(from: Double): Unit =
    cursor = ClickCursor()
    captureCursor = CaptureAudioCursor()
    pending.clear()
    lastClock = None

  /** Schedules every click whose beat lies in the next window of beats (now + look-ahead), exactly once: the window is
    * in beats like the band's and the voice's, so a tempo change in between neither repeats nor drops a click. Call
    * often (e.g. every 25 ms).
    */
  def pump(clock: BeatClock): Unit =
    val c = context
    leaveCaptureMode(c.currentTime)
    // a tempo change (the clock was re-anchored): clicks that have not sounded yet are scheduled again on the new clock
    if cursor.scheduledUntil.isDefined && lastClock.exists(_ != clock) then retime(c.currentTime)
    lastClock = Some(clock)
    val (next, clicks) = cursor.pump(clock, c.currentTime, LookAhead)
    cursor = next
    clicks.foreach(play(c, _))
    if pending.nonEmpty then pending.filterInPlace(_._2.start > c.currentTime)

  /** Capture mode of the main viewer (a capture model or a video clip): every ~25 ms with the running clock (None while
    * paused). The clicks are placed on the captured figure's count clock (CaptureBeatSchedule.clicks), the same ticks
    * the band and the count voice use, so the metronome is heard on every capture and stays locked to the counts.
    * Pause, a capture change and a tempo change behave like the band: pending clicks are cancelled and, after a tempo
    * change, scheduled again on the new clock.
    */
  def pumpCapture(clock: Option[BeatClock], captured: CapturedFigure): Unit =
    // before the first Play there is no AudioContext yet (it is created by the Play gesture): nothing to schedule
    if started || clock.isDefined then pumpCaptureStarted(clock, captured)

  private def pumpCaptureStarted(clock: Option[BeatClock], captured: CapturedFigure): Unit =
    val c   = context
    val now = c.currentTime
    if !captureMode || !lastCapture.contains(captured) then
      // entering capture mode or another capture: clicks still to come are dropped, both cursors start over
      stopPending(now)
      cursor = ClickCursor()
      captureCursor = CaptureAudioCursor()
      lastCapture = Some(captured)
      captureMode = true
    val wasRunning = captureCursor.running
    if wasRunning && clock.exists(cl => lastClock.exists(_ != cl)) then
      val cancelled = stopPending(now)
      captureCursor = CaptureAudioCursor(Retime.resumeFrom(captureCursor.scheduledUntil, cancelled))
    lastClock = clock
    val playback      = clock.map(CapturePlayback(captured, _))
    val (next, ticks) = captureCursor.pump(playback, now, LookAhead)
    captureCursor = next
    CaptureBeatSchedule.clicks(ticks).foreach(play(c, _))
    if pending.nonEmpty then pending.filterInPlace(_._2.start > now)

  /** Leaving capture mode (procedural dancers): capture clicks still to come are dropped, the plain cursor starts over. */
  private def leaveCaptureMode(now: Double): Unit =
    if captureMode then
      stopPending(now)
      cursor = ClickCursor()
      captureCursor = CaptureAudioCursor()
      lastCapture = None
      captureMode = false

  /** Stops the clicks that have not sounded yet; returns their beats and start times. */
  private def stopPending(now: Double): Vector[Retime.Scheduled] =
    val cancelled = pending.filter(_._2.start > now).map(_._2).toVector
    pending.foreach { (osc, s) => if s.start > now then try osc.stop(0) catch case _: Throwable => () }
    pending.filterInPlace(_._2.start <= now)
    cancelled

  private def retime(now: Double): Unit =
    val cancelled = pending.filter(_._2.start > now)
    cancelled.foreach((osc, _) => try osc.stop(0) catch case _: Throwable => ())
    pending.filterInPlace(_._2.start <= now)
    cursor = cursor.resume(Retime.resumeFrom(cursor.scheduledUntil, cancelled.map(_._2)))

  /** Pause / Stop: clicks already scheduled but not yet sounded are cancelled (the longer look-ahead would otherwise
    * leave one or two stray clicks after Pause).
    */
  def cancelPending(): Unit =
    ctx.foreach { c =>
      val now = c.currentTime
      pending.foreach { (osc, s) => if s.start > now then try osc.stop(0) catch case _: Throwable => () }
    }
    pending.clear()

  private def play(c: dom.AudioContext, click: Click): Unit =
    val osc  = c.createOscillator()
    val gain = c.createGain()
    // the sound of the click's level (ClickLevel): accented 1 and 5, normal, soft 4 and 8
    val s    = click.level.sound
    osc.asInstanceOf[js.Dynamic].updateDynamic("type")(s.waveform)
    osc.frequency.value = s.frequency
    val t    = math.max(click.time, c.currentTime)
    gain.gain.setValueAtTime(0.0001, t)
    gain.gain.exponentialRampToValueAtTime(s.peak, t + s.attack)
    gain.gain.exponentialRampToValueAtTime(0.0001, t + s.decay)
    osc.connect(gain)
    gain.connect(MetronomeBus.output(c)) // the metronome mute's gain, then the output
    osc.start(t)
    osc.stop(t + s.stop)
    pending += ((osc, Retime.Scheduled(click.beat.toDouble, t)))
    scheduled += js.Dictionary("count" -> click.count, "beat" -> click.beat.toDouble, "time" -> t,
      "level" -> click.level.toString, "capture" -> captureMode)
    if scheduled.size > 200 then scheduled.remove(0)
