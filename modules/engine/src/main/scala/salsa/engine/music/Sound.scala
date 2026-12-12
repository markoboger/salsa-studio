package salsa.engine.music

/** What one hit sounds like. Sample sounds name a file under web/public/samples (see web/public/samples/ASSETS-LICENSES.md);
  * the others are generated in Web Audio.
  */
enum Sound(val sampleFile: Option[String]):
  case ClaveHit      extends Sound(Some("clave.wav"))
  case CongaOpen     extends Sound(Some("conga-open.wav"))
  case CongaMuted    extends Sound(Some("conga-muted.wav"))
  case TumbaOpen     extends Sound(Some("tumba-open.wav"))
  case BellOpen      extends Sound(Some("cowbell-open.wav"))
  case BellMuted     extends Sound(Some("cowbell-muted.wav"))
  case GuiroLong     extends Sound(Some("guiro-long.wav"))
  case GuiroShort    extends Sound(Some("guiro-short.wav"))
  case BongoHigh     extends Sound(Some("bongo-high.wav"))
  case BongoLow      extends Sound(Some("bongo-low.wav"))
  /** Timbales shell (cáscara) click: no CC0 timbales sample was found, so it is synthesized. */
  case TimbalesShell extends Sound(None)
  /** A bass note (sine + triangle through a low-pass, plucked envelope). */
  case BassTone      extends Sound(None)
  /** A piano-like chord (decaying triangle/sine partials). */
  case PianoTone     extends Sound(None)

object Sound:
  def samples: Vector[Sound] = values.toVector.filter(_.sampleFile.isDefined)
