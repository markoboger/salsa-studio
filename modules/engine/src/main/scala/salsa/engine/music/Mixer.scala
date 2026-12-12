package salsa.engine.music

/** One mixer channel: on/off and a volume 0..100 (volume is model only; the strip shows on/off and solo). */
final case class Channel(on: Boolean = true, volume: Int = Mixer.DefaultVolume):
  require(volume >= 0 && volume <= 100, s"volume must be 0..100, was $volume")

/** The pure mixer: which instruments are audible and at what gain.
  *
  * audible(i) = on && volume > 0 && (no solo || i is soloed).
  *
  * Solo (double click): enters solo on an instrument; the same instrument again leaves solo; another instrument moves
  * the solo to that one (one solo at a time). Soloing an instrument that is off switches it on, otherwise solo would be
  * silence. A single click toggles that instrument's on/off and never leaves solo.
  */
final case class Mixer(channels: Map[Instrument, Channel] = Mixer.defaultChannels, solo: Option[Instrument] = None):
  def channel(i: Instrument): Channel = channels.getOrElse(i, Channel())

  def isOn(i: Instrument): Boolean     = channel(i).on
  def isSoloed(i: Instrument): Boolean = solo.contains(i)
  /** Dimmed in the strip: a solo is active on another instrument. */
  def isDimmed(i: Instrument): Boolean = solo.exists(_ != i)

  def audible(i: Instrument): Boolean =
    val c = channel(i)
    c.on && c.volume > 0 && solo.forall(_ == i)

  /** The channel gain the fade ramps to: 0 when not audible, else level * volume / 100. */
  def targetGain(i: Instrument): Double =
    if audible(i) then i.level * channel(i).volume / 100.0 else 0.0

  def targetGains: Map[Instrument, Double] = Instrument.values.map(i => i -> targetGain(i)).toMap

  /** Single click: on/off. Solo stays as it is. */
  def toggle(i: Instrument): Mixer = set(i, channel(i).copy(on = !channel(i).on))

  def setOn(i: Instrument, on: Boolean): Mixer = set(i, channel(i).copy(on = on))

  def setVolume(i: Instrument, volume: Int): Mixer = set(i, channel(i).copy(volume = math.max(0, math.min(100, volume))))

  /** Double click: enter solo / leave it (same instrument) / move it (another instrument). */
  def toggleSolo(i: Instrument): Mixer =
    if solo.contains(i) then copy(solo = None)
    else setOn(i, true).copy(solo = Some(i))

  def clearSolo: Mixer = copy(solo = None)

  private def set(i: Instrument, c: Channel): Mixer = copy(channels = channels.updated(i, c))

object Mixer:
  val DefaultVolume: Int = 80
  def defaultChannels: Map[Instrument, Channel] = Instrument.values.map(_ -> Channel()).toMap

/** The on/off fade: a short linear gain ramp so switching never clicks. */
object Fade:
  val Seconds: Double = 0.015

  final case class Ramp(startTime: Double, endTime: Double, from: Double, to: Double):
    /** Gain at time t (linear, held before the start and after the end). */
    def gainAt(t: Double): Double =
      if t <= startTime then from
      else if t >= endTime then to
      else from + (to - from) * (t - startTime) / (endTime - startTime)

  def ramp(now: Double, from: Double, to: Double): Ramp = Ramp(now, now + Seconds, from, to)
