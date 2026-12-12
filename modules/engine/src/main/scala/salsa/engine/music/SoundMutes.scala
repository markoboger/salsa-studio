package salsa.engine.music

/** The two master switches of the strip, separate gain stages that never change the per-instrument mixer:
  *   music master mute: silences all eight instruments at once; unmuting restores exactly the previous on/off and solo
  *   metronome mute:    silences only the click track
  */
final case class SoundMutes(musicMuted: Boolean = false, metronomeMuted: Boolean = false):
  def toggleMusic: SoundMutes     = copy(musicMuted = !musicMuted)
  def toggleMetronome: SoundMutes = copy(metronomeMuted = !metronomeMuted)

  /** Target of the music master gain (0 or 1). */
  def musicMasterGain: Double = if musicMuted then 0.0 else 1.0
  /** Target of the metronome gain (0 or 1). */
  def metronomeGain: Double   = if metronomeMuted then 0.0 else 1.0

  /** The channel gain an instrument ends up with through the master stage: its mixer target times the master gain.
    * The mixer itself is untouched, so its on/off and solo state survive muting.
    */
  def effectiveGain(mixer: Mixer, i: Instrument): Double = mixer.targetGain(i) * musicMasterGain

object SoundMutes:
  /** Soft fade of the master stages (seconds), longer than the per-instrument fade. */
  val SoftFadeSeconds: Double = 0.08
