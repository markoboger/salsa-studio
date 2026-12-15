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

/** One metronome click. Counts 1 and 5 are accented; 4 and 8 are soft (ClickLevel). */
final case class Click(time: Double, beat: Long, count: Int, accent: Boolean):
  /** How the click sounds: Accent on 1 and 5, Soft on 4 and 8, Normal otherwise. */
  def level: ClickLevel = ClickLevel.ofCount(count)

/** The oscillator click of a level: waveform, pitch (Hz), peak gain, attack (s, exponential ramp up) and the time (s)
  * after the start at which it has decayed (exponential ramp down); the oscillator stops at stop (s).
  */
final case class ClickSound(waveform: String, frequency: Double, peak: Double, attack: Double, decay: Double, stop: Double)

/** The loudness level of a metronome click per count of the 8-count. */
enum ClickLevel:
  /** Counts 1 and 5: the emphasised click (unchanged). */
  case Accent
  /** Counts 2, 3, 6, 7: the normal click (unchanged). */
  case Normal
  /** Counts 4 and 8 (the pauses of the basic step): a small, soft, delicate click, still audible. */
  case Soft

  def sound: ClickSound = this match
    case Accent => ClickLevel.AccentSound
    case Normal => ClickLevel.NormalSound
    case Soft   => ClickLevel.SoftSound

object ClickLevel:
  /** The accented click as before: square wave, 1760 Hz, peak 0.35, 2 ms attack, decayed after 50 ms. */
  val AccentSound: ClickSound = ClickSound("square", 1760, 0.35, 0.002, 0.05, 0.06)
  /** The normal click as before: square wave, 1100 Hz, peak 0.18. */
  val NormalSound: ClickSound = ClickSound("square", 1100, 0.18, 0.002, 0.05, 0.06)
  /** The soft click on 4 and 8: a pure sine tick, high (3200 Hz), low gain (0.06) and fast decay (18 ms). The attack is the
    * same 2 ms ramp, so it is heard at the same moment as the others (Onset.ClickOnset).
    */
  val SoftSound: ClickSound = ClickSound("sine", 3200, 0.06, 0.002, 0.018, 0.025)

  def ofCount(count: Int): ClickLevel = count match
    case 1 | 5 => Accent
    case 4 | 8 => Soft
    case _     => Normal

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

  /** All clicks whose beat lies in [fromBeat, untilBeat), timed on the clock. Windows in BEATS (like the band's) are the
    * ones to schedule with: consecutive windows never overlap or leave a gap, also when a tempo change re-anchors the
    * clock in between. (Windows in seconds can play a beat twice or drop one then: a beat already scheduled at its old
    * time lies after the new window start, or a beat not yet scheduled falls before it.)
    */
  def clicksBetweenBeats(clock: BeatClock, fromBeat: Double, untilBeat: Double): Vector[Click] =
    if !(untilBeat > fromBeat) then Vector.empty
    else
      val first = math.ceil(fromBeat - 1e-9).toLong
      Iterator.iterate(first)(_ + 1)
        .takeWhile(_.toDouble < untilBeat - 1e-9)
        .map { b => val c = countOf(b); Click(clock.timeOf(b.toDouble), b, c, c == 1 || c == 5) }
        .toVector

/** Where click scheduling has got to: the beat up to which clicks are scheduled (None before the first pump after Play).
  * Same model as the band's MusicCursor and the count voice's VoiceCursor, so clicks, band and voice always agree on
  * which beats are scheduled and at which times, also across tempo changes (the beat is continuous, see BeatClock.withBpm).
  */
final case class ClickCursor(scheduledUntil: Option[Double] = None):
  /** After a tempo change: continue from the given beat (see salsa.engine.music.Retime). */
  def resume(from: Option[Double]): ClickCursor = ClickCursor(from)

  def pump(clock: BeatClock, now: Double, lookAhead: Double = salsa.engine.music.MusicSchedule.LookAhead): (ClickCursor, Vector[Click]) =
    val from  = scheduledUntil.getOrElse(math.max(clock.anchorBeat, clock.beatAt(now)))
    val until = clock.beatAt(now + lookAhead)
    if until <= from then (ClickCursor(Some(from)), Vector.empty)
    else (ClickCursor(Some(until)), ClickTrack.clicksBetweenBeats(clock, from, until))
