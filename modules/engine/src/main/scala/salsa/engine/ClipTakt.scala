package salsa.engine

import salsa.dsl.{CaptureControls, CapturedFigure, CountRange}
import scala.util.matching.Regex

/** Per-clip Takt calibration (web/public/mocap/clip_takt.json, written by tools/mocap/calibrate_clip_takt.py): the
  * clip's music count tempo and the clip time of Count 1, the music beat on which the leader breaks forward with the
  * left foot. The metronome, the count voice, the floor step markers and the music all follow this one grid.
  */
final case class ClipTakt(sourceBpm: Double, firstCountAt: Double, bars: Int = 0):
  def secondsPerCount: Double = 60.0 / sourceBpm

object ClipTakt:
  val ManifestUrl: String = "mocap/clip_takt.json"

  private val EntryRe: Regex  = """"([^"]+)"\s*:\s*\{([^{}]*)\}""".r
  private val BpmRe: Regex    = """"sourceBpm"\s*:\s*(-?\d+(?:\.\d+)?)""".r
  private val FirstRe: Regex  = """"firstCountAt"\s*:\s*(-?\d+(?:\.\d+)?)""".r
  private val BarsRe: Regex   = """"bars"\s*:\s*(\d+)""".r

  /** Reads the "clips" object of clip_takt.json (takes are only listed for verification and are not applied). */
  def decode(json: String): Map[String, ClipTakt] =
    if json == null || json.isEmpty then Map.empty
    else
      val start = json.indexOf("\"clips\"")
      val end   = json.indexOf("\"takesVerification\"")
      val slice =
        if start < 0 then ""
        else if end > start then json.substring(start, end)
        else json.substring(start)
      EntryRe.findAllMatchIn(slice).flatMap { m =>
        val body  = m.group(2)
        val bpm   = BpmRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption)
        val first = FirstRe.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption)
        val bars  = BarsRe.findFirstMatchIn(body).flatMap(_.group(1).toIntOption).getOrElse(0)
        for b <- bpm; f <- first if b > 0.0 && f >= 0.0 yield m.group(1) -> ClipTakt(b, f, bars)
      }.toMap

  /** The captured YouTube / PromptHMR figure on its calibrated Takt: count 1 at the calibrated firstCountAt, the count
    * length of the music tempo, and a loop of the whole 8-count bars that fit between Count 1 and the clip end, so the
    * loop seam falls on a Count 1 and the metronome never counts the intro before the first Count 1. Without a usable
    * calibration (missing, or not even one bar fits) the figure is returned unchanged.
    */
  def applyTo(figure: CapturedFigure, takt: Option[ClipTakt]): CapturedFigure =
    takt match
      case None => figure
      case Some(t) =>
        val spc      = t.secondsPerCount
        val duration = figure.clip.durationSeconds
        val counts   = figure.counts
        val bars     = math.floor((duration - t.firstCountAt + 1e-6) / (counts * spc)).toInt
        if bars < 1 || t.firstCountAt + counts * spc > duration + 1e-6 then figure
        else
          val binding = figure.binding.copy(firstCountAt = t.firstCountAt, secondsPerCount = spc)
          figure.copy(
            binding = binding,
            controls = figure.controls.copy(countRange = Some(CountRange(1, bars * counts)))
          )
