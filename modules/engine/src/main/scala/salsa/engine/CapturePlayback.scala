package salsa.engine

import salsa.dsl.CapturedFigure

/** Plays a captured figure in sync with the studio's beat clock: the studio tempo drives the count position, the
  * binding turns it into clip time, so the captured dancers follow the studio tempo, not the video's.
  */
final case class CapturePlayback(captured: CapturedFigure, clock: BeatClock):
  private def binding = captured.binding

  /** Count position (0.0 = count 1) at audio time. */
  def countPositionAt(time: Double): Double = clock.beatAt(time)

  /** The clip time to show at audio time. */
  def clipTimeAt(time: Double): Double = binding.clipTimeAt(countPositionAt(time))

  /** The 1-based count (1..counts of the figure) being danced at audio time. */
  def countAt(time: Double): Int =
    val n = captured.counts
    ((math.floor(countPositionAt(time) + 1e-9).toInt % n) + n) % n + 1

  /** How fast the clip runs relative to the video: studio bpm / video bpm. */
  def playbackRate: Double = clock.bpm / binding.sourceBpm

  /** The same playback at another studio tempo, continuous at the given time. */
  def withBpm(bpm: Double, at: Double): CapturePlayback = copy(clock = clock.withBpm(bpm, at))

object CapturePlayback:
  /** Start the captured figure on count 1 at the given time; by default at the dancers' own tempo. */
  def start(captured: CapturedFigure, time: Double, bpm: Option[Double] = None): CapturePlayback =
    CapturePlayback(captured, BeatClock.start(bpm.getOrElse(captured.binding.sourceBpm), time))
