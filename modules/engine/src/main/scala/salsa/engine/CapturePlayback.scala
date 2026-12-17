package salsa.engine

import salsa.dsl.CapturedFigure

/** Plays a captured figure in sync with the studio's beat clock: the studio tempo drives the count position, the
  * figure's binding and controls (count range, loop/once, phase offset) turn it into clip time, so the captured dancers
  * follow the studio tempo, not the video's.
  */
final case class CapturePlayback(captured: CapturedFigure, clock: BeatClock):
  private def binding = captured.binding

  /** Count position (0.0 = the first played count) at audio time. */
  def countPositionAt(time: Double): Double = clock.beatAt(time)

  /** The audio time at which the playback reaches a position (the inverse of countPositionAt). */
  def timeOfPosition(position: Double): Double = clock.timeOf(position)

  /** The clip time to show at audio time. */
  def clipTimeAt(time: Double): Double = captured.clipTimeAt(countPositionAt(time))

  /** The captured frame shown at audio time. */
  def frameAt(time: Double): Int = captured.clip.frameAt(clipTimeAt(time))

  /** The 1-based count of the figure being danced at audio time. */
  def countAt(time: Double): Int = captured.countAt(countPositionAt(time))

  /** Whether a playback that does not loop (captured.once) has played its counts. */
  def isFinishedAt(time: Double): Boolean = captured.isFinishedAt(countPositionAt(time))

  /** How fast the clip runs relative to the video: studio bpm / video bpm. */
  def playbackRate: Double = clock.bpm / binding.sourceBpm

  /** The same playback at another studio tempo, continuous at the given time. */
  def withBpm(bpm: Double, at: Double): CapturePlayback = copy(clock = clock.withBpm(bpm, at))

object CapturePlayback:
  /** Start the captured figure on its first played count at the given time; by default at the dancers' own tempo. */
  def start(captured: CapturedFigure, time: Double, bpm: Option[Double] = None): CapturePlayback =
    CapturePlayback(captured, BeatClock.start(bpm.getOrElse(captured.binding.sourceBpm), time))

  /** Continue at a playback position (e.g. after a pause): the position is reached at the given time. */
  def resume(captured: CapturedFigure, bpm: Double, position: Double, time: Double): CapturePlayback =
    CapturePlayback(captured, BeatClock.start(bpm, time, position))
