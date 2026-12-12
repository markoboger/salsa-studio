package salsa.engine

/** Maps audio-clock time (seconds, AudioContext.currentTime) to beats and back.
  * anchorBeat is the beat position at anchorTime; changing the tempo re-anchors so the position stays continuous.
  */
final case class BeatClock(bpm: Double, anchorTime: Double, anchorBeat: Double):
  require(bpm > 0, "bpm must be positive")
  def secondsPerBeat: Double         = 60.0 / bpm
  def beatAt(time: Double): Double   = anchorBeat + (time - anchorTime) / secondsPerBeat
  def timeOf(beat: Double): Double   = anchorTime + (beat - anchorBeat) * secondsPerBeat
  def withBpm(newBpm: Double, at: Double): BeatClock = BeatClock(newBpm, at, beatAt(at))

object BeatClock:
  def start(bpm: Double, time: Double, beat: Double = 0): BeatClock = BeatClock(bpm, time, beat)

object Tempo:
  val Min: Double      = 80
  val Max: Double      = 220
  val Default: Double  = 180
  val Practice: Double = 120
  def clamp(bpm: Double): Double = math.max(Min, math.min(Max, bpm))

/** One metronome click. Counts 1 and 5 are accented. */
final case class Click(time: Double, beat: Long, count: Int, accent: Boolean)

object ClickTrack:
  def countOf(beat: Long): Int = (Math.floorMod(beat, 8L) + 1).toInt

  /** All clicks with from <= time < until, for look-ahead scheduling on the audio clock. */
  def clicksBetween(clock: BeatClock, from: Double, until: Double): Vector[Click] =
    // compare times (not beats) on both ends so adjacent windows never overlap or leave gaps
    val first = math.floor(clock.beatAt(from)).toLong - 1
    Iterator
      .iterate(first)(_ + 1)
      .map(b => (b, clock.timeOf(b.toDouble)))
      .dropWhile(_._2 < from)
      .takeWhile(_._2 < until)
      .map { (b, t) => val c = countOf(b); Click(t, b, c, c == 1 || c == 5) }
      .toVector
