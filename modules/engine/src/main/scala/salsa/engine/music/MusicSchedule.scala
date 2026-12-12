package salsa.engine.music

import salsa.engine.BeatClock

/** A hit placed on the audio clock. beat is the absolute timeline beat; time is AudioContext time. */
final case class MusicEvent(time: Double, beat: Double, hit: Hit):
  /** How long a tone sounds in seconds at the clock's tempo. */
  def durationAt(clock: BeatClock): Double = hit.lengthSteps / RhythmPatterns.StepsPerBeat * clock.secondsPerBeat

/** Look-ahead scheduling of the patterns on the beat clock.
  *
  * Windows are measured in BEATS, not seconds: consecutive windows [from, until) never overlap or leave a gap, and a
  * tempo change (BeatClock.withBpm keeps the beat continuous) neither repeats nor skips a hit. The 8-count loops: beat
  * b plays pattern step floorMod(2b, 16); the lead-in beat -1 is count 8 of the bar before.
  */
object MusicSchedule:
  /** Seconds of audio scheduled ahead of the clock, for the band, the click and the count voice alike. The count voice
    * starts its words up to Onset.MaxVoiceAdvance (0.2 s) before their beat, to put the vowel on it, so the look-ahead
    * must be longer than that.
    */
  val LookAhead: Double = 0.25

  /** Every hit whose beat lies in [fromBeat, untilBeat), timed on the clock. */
  def eventsBetweenBeats(clock: BeatClock, fromBeat: Double, untilBeat: Double,
      hits: Int => Vector[Hit] = RhythmPatterns.byStep): Vector[MusicEvent] =
    if !(untilBeat > fromBeat) then Vector.empty
    else
      val spb   = RhythmPatterns.StepsPerBeat
      val first = math.ceil(fromBeat * spb - 1e-9).toLong
      Iterator.iterate(first)(_ + 1)
        .map(k => (k, k.toDouble / spb))
        .takeWhile(_._2 < untilBeat - 1e-9)
        .flatMap { (k, beat) =>
          val step = Math.floorMod(k, RhythmPatterns.Steps.toLong).toInt
          hits(step).map(h => MusicEvent(clock.timeOf(beat), beat, h))
        }
        .toVector

/** Where scheduling has got to: the beat up to which hits are scheduled (None while paused or stopped).
  *
  * No clock (Pause, Stop, a beat button or the scrubber, which all pause): nothing is scheduled. Play (a clock appears):
  * scheduling starts at the clock's start beat, so after a seek the music resumes from the new beat. A tempo change
  * while playing re-anchors the clock with the beat continuous, so the cursor is kept: no jump and no drift.
  */
final case class MusicCursor(scheduledUntil: Option[Double] = None):
  /** One pump: the new cursor and the events to schedule now (audio time now). */
  def pump(clock: Option[BeatClock], now: Double, lookAhead: Double = MusicSchedule.LookAhead,
      hits: Int => Vector[Hit] = RhythmPatterns.byStep): (MusicCursor, Vector[MusicEvent]) =
    clock match
      case None => (MusicCursor(None), Vector.empty)
      case Some(c) =>
        val from  = scheduledUntil.getOrElse(math.max(c.anchorBeat, c.beatAt(now)))
        val until = c.beatAt(now + lookAhead)
        if until <= from then (MusicCursor(Some(from)), Vector.empty)
        else (MusicCursor(Some(until)), MusicSchedule.eventsBetweenBeats(c, from, until, hits))

  def stop: MusicCursor = MusicCursor(None)

  /** After a tempo change: continue from the given beat (see Retime). */
  def resume(from: Option[Double]): MusicCursor = MusicCursor(from)

  def running: Boolean = scheduledUntil.isDefined
