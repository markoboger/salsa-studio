package salsa.engine.music

import scala.util.Try

/** Every sound switch of the strip as one value: the music and metronome mutes, the count voice (master and counts
  * 1..8) and the per-instrument mixer (on/off, volume, solo). Stored in the browser (localStorage) so the settings
  * survive a page reload, e.g. the full reloads Vite does when the Scala.js output changes during development.
  */
final case class SoundState(mutes: SoundMutes = SoundMutes(), voice: CountVoice = CountVoice.Default, mixer: Mixer = Mixer()):
  /** The events that do not touch the sound switches leave them exactly as they are. */
  def after(e: SoundEvent): SoundState = e match
    case SoundEvent.SetMutes(m)  => copy(mutes = m)
    case SoundEvent.SetVoice(v)  => copy(voice = v)
    case SoundEvent.SetMixer(x)  => copy(mixer = x)
    case _                       => this

object SoundState:
  val StorageKey: String    = "salsa-studio:sound"
  val Default: SoundState   = SoundState()

  def encode(s: SoundState): String =
    val off    = Instrument.values.filterNot(s.mixer.isOn).map(_.toString).mkString(",")
    val vols   = Instrument.values.filter(i => s.mixer.channel(i).volume != Mixer.DefaultVolume)
      .map(i => s"$i:${s.mixer.channel(i).volume}").mkString(",")
    val counts = (1 to 8).filter(s.voice.isEnabled).mkString(",")
    List(
      "v1",
      s"musicMuted=${s.mutes.musicMuted}",
      s"metronomeMuted=${s.mutes.metronomeMuted}",
      s"voiceMaster=${s.voice.masterOn}",
      "lang=" + s.voice.language.code,
      s"counts=$counts",
      s"off=$off",
      s"solo=${s.mixer.solo.fold("")(_.toString)}",
      s"vol=$vols"
    ).mkString(";")

  private def bool(kv: Map[String, String], k: String, default: Boolean): Boolean =
    kv.get(k).flatMap(v => Try(v.toBoolean).toOption).getOrElse(default)

  private def names(kv: Map[String, String], k: String): List[String] =
    kv.get(k).toList.flatMap(_.split(",").toList).map(_.trim).filter(_.nonEmpty)

  private def instrument(n: String): Option[Instrument] = Instrument.values.find(_.toString == n)

  /** Lenient decoding: input that is not a v1 record yields None (the caller uses the defaults); inside a v1 record a
    * missing or broken field falls back to its default, unknown instrument names are ignored.
    */
  def decode(raw: String): Option[SoundState] =
    if raw == null then None
    else
      val parts = raw.split(";").toList
      if !parts.headOption.contains("v1") then None
      else
        val kv = parts.tail.flatMap { p =>
          p.split("=", 2) match
            case Array(k, v) => Some(k -> v)
            case _           => None
        }.toMap
        val mutes = SoundMutes(bool(kv, "musicMuted", false), bool(kv, "metronomeMuted", false))
        val counts = kv.get("counts") match
          case None    => CountVoice.DefaultEnabled
          case Some(_) => names(kv, "counts").flatMap(n => Try(n.toInt).toOption).filter(c => c >= 1 && c <= 8).toSet
        val language = kv.get("lang").flatMap(CountLanguage.fromCode).getOrElse(CountLanguage.Default) // missing or unknown: German
        val voice = CountVoice(counts, bool(kv, "voiceMaster", CountVoice.Default.masterOn), language)
        val off   = names(kv, "off").flatMap(instrument).toSet
        val vols  = names(kv, "vol").flatMap { p =>
          p.split(":", 2) match
            case Array(n, v) => for i <- instrument(n); x <- Try(v.toInt).toOption if x >= 0 && x <= 100 yield i -> x
            case _           => None
        }.toMap
        val channels = Instrument.values.map(i => i -> Channel(on = !off.contains(i), volume = vols.getOrElse(i, Mixer.DefaultVolume))).toMap
        val solo = kv.get("solo").flatMap(instrument)
        Some(SoundState(mutes, voice, Mixer(channels, solo)))

  /** What to restore from a stored value: the decoded state, or the defaults when nothing (or nothing usable) is stored. */
  def restore(raw: Option[String]): SoundState = raw.flatMap(decode).getOrElse(Default)

/** Things that happen in the app while sound settings are set. Only the three sound changes alter the SoundState. */
enum SoundEvent:
  case SetMutes(mutes: SoundMutes)
  case SetVoice(voice: CountVoice)
  case SetMixer(mixer: Mixer)
  case TempoChange
  case BeatButton
  case Play
  case Pause
  case Stop
  case FigureChange
  case Rerender
  case PageReload
