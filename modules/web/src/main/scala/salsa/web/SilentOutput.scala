package salsa.web

import org.scalajs.dom
import salsa.engine.music.SilentMode

/** App-level silent test mode (see salsa.engine.music.SilentMode): read once from the page URL (?silent=1) and
  * localStorage['salsa-studio:silent']. Nothing is written back, and the persisted sound settings
  * ("salsa-studio:sound") are not touched.
  *
  * In silent mode every audio output (music master, metronome bus, count voice) connects to one gain node fixed at 0
  * instead of the AudioContext destination, so nothing is audible while scheduling continues unchanged.
  */
object SilentOutput:
  val silent: Boolean =
    def stored: Option[String] =
      try Option(dom.window.localStorage.getItem(SilentMode.StorageKey))
      catch case _: Throwable => None
    try SilentMode.enabled(dom.window.location.search, stored)
    catch case _: Throwable => false

  private var node: Option[(dom.AudioContext, dom.GainNode)] = None

  /** Where the music master, the metronome bus and the count voice connect: the real output, or in silent mode a gain
    * node fixed at 0 that leads to the real output.
    */
  def destination(c: dom.AudioContext): dom.AudioNode =
    if !silent then c.destination
    else
      node.filter(_._1 == c).map(_._2).getOrElse {
        val g = c.createGain()
        g.gain.value = 0.0
        g.connect(c.destination)
        node = Some(c -> g)
        g
      }

  /** The silent stage's gain (0) in silent mode, None otherwise. */
  def gain: Option[Double] = if silent then Some(node.fold(0.0)(_._2.gain.value)) else None

  /** Output gain of the music master as heard: 0 in silent mode (None before the first Play, as without silent mode). */
  def masterGain(raw: Option[Double]): Option[Double] = raw.map(SilentMode.outputGain(silent, _))

  /** Output gain of the metronome bus or the count voice as heard: 0 in silent mode (even before their node exists). */
  def stageGain(raw: Option[Double]): Option[Double] = if silent then Some(0.0) else raw
