package salsa.engine.music

/** The eight instruments of the rhythm section. Percussion plays CC0 samples (timbales: a Web Audio synth, no free
  * sample found); bass and piano play generated tones from MIDI note numbers.
  *
  * @param label   the name shown on the toggle button
  * @param level   the instrument's fixed level in the mix (0..1), before the channel volume
  * @param sampled whether its sounds are CC0 samples (false: synthesized in Web Audio)
  */
enum Instrument(val label: String, val level: Double, val sampled: Boolean):
  case Clave    extends Instrument("Clave", 0.80, true)
  case Conga    extends Instrument("Conga", 0.85, true)
  case Cowbell  extends Instrument("Cowbell", 0.45, true)
  case Guiro    extends Instrument("Güiro", 0.50, true)
  case Bongos   extends Instrument("Bongos", 0.60, true)
  case Timbales extends Instrument("Timbales", 0.45, false)
  case Bass     extends Instrument("Bass", 0.75, false)
  case Piano    extends Instrument("Piano", 0.40, false)

  def tonal: Boolean = this == Instrument.Bass || this == Instrument.Piano
