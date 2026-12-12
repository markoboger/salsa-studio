package salsa.web

import org.scalajs.dom
import salsa.engine.music.SoundMutes

/** The metronome mute's gain stage: every click of ClickPlayer goes through this gain before the output. One bus per
  * AudioContext (the app has one). Muting ramps it softly to 0, unmuting back to 1; the click scheduling is unchanged.
  */
object MetronomeBus:
  private var ctx: Option[dom.AudioContext] = None
  private var bus: Option[dom.GainNode]     = None
  private var target: Double                = 1.0

  /** The node the clicks connect to (created on the first click). */
  def output(c: dom.AudioContext): dom.AudioNode =
    bus.filter(_ => ctx.contains(c)).getOrElse {
      val g = c.createGain()
      g.gain.value = target
      g.connect(SilentOutput.destination(c)) // silent test mode: a gain fixed at 0 before the output
      ctx = Some(c)
      bus = Some(g)
      g
    }

  /** Ramp the metronome gain softly to 0 (muted) or 1 (audible); remembered if no click has played yet. */
  def setGain(to: Double): Unit =
    target = to
    for c <- ctx; g <- bus do
      val now = c.currentTime
      g.gain.cancelScheduledValues(now)
      g.gain.setValueAtTime(g.gain.value, now)
      g.gain.linearRampToValueAtTime(to, now + SoundMutes.SoftFadeSeconds)

  def gain: Option[Double] = bus.map(_.gain.value)
