package salsa.engine.music

import salsa.engine.CaptureTake
import scala.util.matching.Regex

/** Which music source plays alongside the animation: the clip's own extracted video audio, an openly licensed salsa
  * song (tempo-matched and beat-aligned to the clip), or the built-in synthesized rhythm section.
  */
enum MusicMode:
  case OriginalVideo
  case BuiltInRhythm
  case Song(id: String)

  def code: String = this match
    case OriginalVideo => "video"
    case BuiltInRhythm => "rhythm"
    case Song(id)      => "song:" + id

object MusicMode:
  val Default: MusicMode = Song("no-frills-cumbia")

  def parse(raw: String): MusicMode =
    if raw == null then Default
    else raw.trim match
      case "video"  => OriginalVideo
      case "rhythm" => BuiltInRhythm
      case s if s.startsWith("song:") && s.length > 5 => Song(s.substring(5))
      case _        => Default

/** One openly licensed salsa/Latin track from web/public/music/songs.json. */
final case class SongEntry(
    id: String,
    title: String,
    artist: String,
    style: String,
    license: String,
    licenseUrl: String,
    sourceUrl: String,
    attribution: String,
    audio: String,
    bpm: Double,
    firstBeatSec: Double,
    durationSec: Double,
    grooveStartSec: Double = 0.0,
    grooveEndSec: Double = 0.0
):
  def dropdownLabel: String = s"$title — $artist (${bpm.round} BPM)"

  /** Mid-song Count-1 downbeat where playback starts (falls back to firstBeatSec for older manifests). */
  def grooveStart: Double = if grooveStartSec > 0.0 then grooveStartSec else firstBeatSec

  /** End of the usable groove, a whole number of 8-beat phrases after grooveStart (falls back to the track end). */
  def grooveEnd: Double = if grooveEndSec > grooveStart then grooveEndSec else durationSec

/** Extracted original video audio and detected beat grid for one clip (from web/public/mocap/video_audio/manifest.json). */
final case class ClipAudioEntry(
    audio: String,
    bpm: Double,
    firstBeatSec: Double,
    durationSec: Double,
    downbeatConfidence: Double = 0.0
)

/** Zero-dependency JSON decoders for songs.json and video_audio/manifest.json (matching TrainingMocapIndex). */
object SongCatalog:
  val ManifestUrl: String = "music/songs.json"

  private val ObjRe: Regex = """\{[^{}]*\}""".r
  private def strField(obj: String, key: String): String =
    val re = ("\"" + Regex.quote(key) + "\"\\s*:\\s*\"((?:\\\\.|[^\"\\\\])*)\"").r
    re.findFirstMatchIn(obj).map(m => unescape(m.group(1))).getOrElse("")

  private def numField(obj: String, key: String, fallback: Double = 0.0): Double =
    val re = ("\"" + Regex.quote(key) + "\"\\s*:\\s*(-?\\d+(?:\\.\\d+)?)").r
    re.findFirstMatchIn(obj).flatMap(_.group(1).toDoubleOption).getOrElse(fallback)

  private def unescape(s: String): String =
    val sb = new StringBuilder(s.length)
    var i = 0
    while i < s.length do
      if s.charAt(i) == '\\' && i + 1 < s.length then
        s.charAt(i + 1) match
          case '"'  => sb.append('"'); i += 2
          case '\\' => sb.append('\\'); i += 2
          case '/'  => sb.append('/'); i += 2
          case 'n'  => sb.append('\n'); i += 2
          case 't'  => sb.append('\t'); i += 2
          case 'u' if i + 5 < s.length =>
            val hex = s.substring(i + 2, i + 6)
            scala.util.Try(Integer.parseInt(hex, 16).toChar).toOption.foreach(sb.append)
            i += 6
          case c => sb.append(c); i += 2
      else
        sb.append(s.charAt(i))
        i += 1
    sb.toString

  def decode(json: String): Vector[SongEntry] =
    if json == null || json.isEmpty then Vector.empty
    else
      ObjRe.findAllIn(json).flatMap { obj =>
        val id    = strField(obj, "id")
        val audio = strField(obj, "audio")
        if id.nonEmpty && audio.nonEmpty then
          Some(
            SongEntry(
              id = id,
              title = strField(obj, "title"),
              artist = strField(obj, "artist"),
              style = strField(obj, "style"),
              license = strField(obj, "license"),
              licenseUrl = strField(obj, "licenseUrl"),
              sourceUrl = strField(obj, "sourceUrl"),
              attribution = strField(obj, "attribution"),
              audio = audio,
              bpm = numField(obj, "bpm", 145.0),
              firstBeatSec = numField(obj, "firstBeatSec", 0.0),
              durationSec = numField(obj, "durationSec", 0.0),
              grooveStartSec = numField(obj, "grooveStartSec", 0.0),
              grooveEndSec = numField(obj, "grooveEndSec", 0.0)
            )
          )
        else None
      }.toVector

object ClipAudioManifest:
  val ManifestUrl: String = "mocap/video_audio/manifest.json"

  def takeKey(take: CaptureTake): String = s"take:${take.toString}"

  private val EntryRe: Regex = """"([^"]+)"\s*:\s*\{([^{}]*)\}""".r
  private val AudioRe: Regex = """"audio"\s*:\s*"([^"]+)"""".r
  private val BpmRe: Regex   = """"bpm"\s*:\s*(-?\d+(?:\.\d+)?)""".r
  private val FirstRe: Regex = """"firstBeatSec"\s*:\s*(-?\d+(?:\.\d+)?)""".r
  private val DurRe: Regex   = """"durationSec"\s*:\s*(-?\d+(?:\.\d+)?)""".r
  private val ConfRe: Regex  = """"downbeatConfidence"\s*:\s*(-?\d+(?:\.\d+)?)""".r

  def decode(json: String): Map[String, ClipAudioEntry] =
    if json == null || json.isEmpty then Map.empty
    else
      val clipsIdx = json.indexOf("\"clips\"")
      val slice    = if clipsIdx >= 0 then json.substring(clipsIdx) else json
      EntryRe.findAllMatchIn(slice).flatMap { m =>
        val key  = m.group(1)
        val body = m.group(2)
        AudioRe.findFirstMatchIn(body).map { am =>
          key -> ClipAudioEntry(
            audio = am.group(1),
            bpm = BpmRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).getOrElse(145.0),
            firstBeatSec = FirstRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).getOrElse(0.0),
            durationSec = DurRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).getOrElse(0.0),
            downbeatConfidence = ConfRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).getOrElse(0.0)
          )
        }
      }.toMap

/** Pure timing and tempo-matching math for original clip audio and tempo-adjusted open salsa songs. */
object MusicSync:
  val MinRate: Double           = 0.5
  val MaxRate: Double           = 2.0
  val DriftToleranceSec: Double = 0.08
  val MaxNudgeMs: Double        = 4000.0

  def clampRate(raw: Double): Double =
    if raw.isNaN || raw.isInfinite || raw <= 0.0 then 1.0
    else math.max(MinRate, math.min(MaxRate, raw))

  def clampNudgeMs(ms: Double): Double =
    if ms.isNaN || ms.isInfinite then 0.0
    else math.max(-MaxNudgeMs, math.min(MaxNudgeMs, ms))

  /** Resolves the requested mode against what is actually available for the current clip/figure. */
  def effectiveMode(requested: MusicMode, hasClipAudio: Boolean, hasSong: Boolean): MusicMode =
    requested match
      case MusicMode.OriginalVideo => if hasClipAudio then MusicMode.OriginalVideo else MusicMode.BuiltInRhythm
      case s: MusicMode.Song       => if hasSong then s else MusicMode.BuiltInRhythm
      case MusicMode.BuiltInRhythm => MusicMode.BuiltInRhythm

  /** True when the built-in synthesized rhythm section should be silent (either muted by the user, or replaced by
    * original video audio or an open salsa song).
    */
  def shouldMuteBuiltInBand(effective: MusicMode, musicMuted: Boolean): Boolean =
    musicMuted || effective != MusicMode.BuiltInRhythm

  /** Playback rate of the clip's own video audio so it stays locked to the GLB animation speed. */
  def videoPlaybackRate(playbackBpm: Double, bindingSourceBpm: Double): Double =
    if playbackBpm <= 0.0 || bindingSourceBpm <= 0.0 then 1.0
    else clampRate(playbackBpm / bindingSourceBpm)

  /** Target audio time in seconds for original video audio (audio t=0 is GLB frame 0, plus optional manual nudge). */
  def videoTargetTime(clipTime: Double, nudgeMs: Double, durationSec: Double): Double =
    if clipTime.isNaN || clipTime.isInfinite then 0.0
    else
      val raw = math.max(0.0, clipTime + clampNudgeMs(nudgeMs) / 1000.0)
      if durationSec > 0.05 then math.min(raw, math.max(0.0, durationSec - 0.02)) else raw

  /** Playback rate of an openly licensed song so one song beat lasts exactly one beat of the app's Takt at the
    * current playback speed (pitch preserved in HTMLAudio). The metronome and count voice click on that same Takt,
    * so the song stays on their beats. bindingSourceBpm / clipAudioBpm are kept for callers but the Takt tempo is
    * playbackBpm.
    */
  def songPlaybackRate(
      playbackBpm: Double,
      bindingSourceBpm: Double,
      clipAudioBpm: Double,
      songBpm: Double
  ): Double =
    if playbackBpm <= 0.0 || songBpm <= 0.0 then 1.0
    else clampRate(playbackBpm / songBpm)

  /** Beat position of the app's Takt at a captured clip time: 0.0 on the binding's count 1 (bindingFirstCountAt),
    * one per count of the binding (bindingSourceBpm). This is the grid the metronome and count voice use.
    */
  def taktBeatAtClipTime(clipTime: Double, bindingFirstCountAt: Double, bindingSourceBpm: Double): Double =
    if clipTime.isNaN || clipTime.isInfinite || bindingSourceBpm <= 0.0 then 0.0
    else (clipTime - bindingFirstCountAt) * bindingSourceBpm / 60.0

  /** Song position for a Takt beat position: beat 0 (Count 1) is the song's mid-song groove start, every further Takt
    * beat advances one song beat, and the position wraps modulo a whole number of 8-beat phrases strictly inside
    * [grooveStart, grooveEnd], so it never returns to the intro. The manual nudge is in milliseconds of Takt time.
    */
  def songTimeForTaktBeat(
      taktBeat: Double,
      grooveStartSec: Double,
      grooveEndSec: Double,
      songBpm: Double,
      songDurationSec: Double,
      nudgeMs: Double,
      taktBpm: Double
  ): Double =
    if taktBeat.isNaN || taktBeat.isInfinite || songBpm <= 0.0 then math.max(0.0, grooveStartSec)
    else
      val songSpb    = 60.0 / songBpm
      val nudgeBeats = if taktBpm > 0.0 then clampNudgeMs(nudgeMs) / 1000.0 * taktBpm / 60.0 else 0.0
      val totalBeats = taktBeat + nudgeBeats
      val end        = if grooveEndSec > grooveStartSec then grooveEndSec else songDurationSec
      val phrases    = if end > grooveStartSec then math.floor((end - grooveStartSec) / songSpb / 8.0 + 1e-6) else 0.0
      val wrapped =
        if phrases >= 1.0 then
          val cycle = phrases * 8.0
          ((totalBeats % cycle) + cycle) % cycle
        else math.max(0.0, totalBeats)
      val t = grooveStartSec + wrapped * songSpb
      if songDurationSec > 0.05 then math.max(0.0, math.min(t, songDurationSec - 0.02)) else math.max(0.0, t)

  /** Song position for a captured clip (YouTube/PromptHMR clip or Library of Dance take), locked to the app's Takt:
    * the binding's count grid (firstCountAt, sourceBpm), which the metronome and count voice follow.
    */
  def songTargetTimeOnTakt(
      clipTime: Double,
      bindingFirstCountAt: Double,
      bindingSourceBpm: Double,
      grooveStartSec: Double,
      grooveEndSec: Double,
      songBpm: Double,
      songDurationSec: Double,
      nudgeMs: Double
  ): Double =
    songTimeForTaktBeat(
      taktBeatAtClipTime(clipTime, bindingFirstCountAt, bindingSourceBpm),
      grooveStartSec, grooveEndSec, songBpm, songDurationSec, nudgeMs, bindingSourceBpm
    )

  /** Target playback position (seconds) in an open salsa song so the song's count 1 and beat grid stay aligned with
    * the clip's beat grid (and manual nudge), wrapping on 8-beat phrase boundaries inside the groove.
    */
  def songTargetTime(
      clipTime: Double,
      clipFirstBeatSec: Double,
      clipAudioBpm: Double,
      songFirstBeatSec: Double,
      songBpm: Double,
      songDurationSec: Double,
      nudgeMs: Double,
      songGrooveEndSec: Double = 0.0
  ): Double =
    songTargetTimeOnTakt(clipTime, clipFirstBeatSec, clipAudioBpm, songFirstBeatSec, songGrooveEndSec, songBpm,
      songDurationSec, nudgeMs)

  /** Song position for a procedural DSL figure: the beat clock IS the Takt, so beat 0 (Count 1) is the groove start. */
  def songTargetTimeOnBeats(
      beat: Double,
      songFirstBeatSec: Double,
      songBpm: Double,
      songDurationSec: Double,
      nudgeMs: Double,
      songGrooveEndSec: Double = 0.0,
      playbackBpm: Double = 0.0
  ): Double =
    songTimeForTaktBeat(beat, songFirstBeatSec, songGrooveEndSec, songBpm, songDurationSec, nudgeMs,
      if playbackBpm > 0.0 then playbackBpm else songBpm)

  /** Millisecond equivalent of shifting by `beats` at `bpm`. */
  def beatNudgeMs(bpm: Double, beats: Double): Double =
    if bpm <= 0.0 || bpm.isNaN then 0.0
    else math.round(beats * 60000.0 / bpm).toDouble

  /** True when the audio element has drifted more than DriftToleranceSec from the target time. */
  def needsResync(actualSec: Double, targetSec: Double): Boolean =
    actualSec.isNaN || math.abs(actualSec - targetSec) > DriftToleranceSec
