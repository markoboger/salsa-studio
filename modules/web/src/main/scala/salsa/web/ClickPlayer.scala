package salsa.web

import org.scalajs.dom
import salsa.engine.{BeatClock, Click, ClickTrack}
import scala.scalajs.js

/** Oscillator click track on the Web Audio clock. The AudioContext is created on the first user gesture. */
final class ClickPlayer:
  private var ctx: Option[dom.AudioContext] = None
  private var scheduledUntil: Double        = 0
  val LookAhead: Double                     = 0.12

  def context: dom.AudioContext =
    ctx.getOrElse { val c = dom.AudioContext(); ctx = Some(c); c }

  def now: Double = ctx.fold(0.0)(_.currentTime)
  def started: Boolean = ctx.isDefined

  def reset(from: Double): Unit = scheduledUntil = from

  /** Schedules every click in [scheduledUntil, now + look-ahead). Call often (e.g. every 25 ms). */
  def pump(clock: BeatClock): Unit =
    val c     = context
    val until = c.currentTime + LookAhead
    if until > scheduledUntil then
      ClickTrack.clicksBetween(clock, scheduledUntil, until).foreach(play(c, _))
      scheduledUntil = until

  private def play(c: dom.AudioContext, click: Click): Unit =
    val osc  = c.createOscillator()
    val gain = c.createGain()
    osc.asInstanceOf[js.Dynamic].updateDynamic("type")("square")
    osc.frequency.value = if click.accent then 1760 else 1100
    val t    = math.max(click.time, c.currentTime)
    val peak = if click.accent then 0.35 else 0.18
    gain.gain.setValueAtTime(0.0001, t)
    gain.gain.exponentialRampToValueAtTime(peak, t + 0.002)
    gain.gain.exponentialRampToValueAtTime(0.0001, t + 0.05)
    osc.connect(gain)
    gain.connect(c.destination)
    osc.start(t)
    osc.stop(t + 0.06)
