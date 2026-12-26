package salsa.engine

import salsa.engine.music.{CountLanguage, Hit, Instrument, MusicSchedule, RhythmPatterns, VoiceEvent}

/** One eighth-note tick of a captured figure's playback, on the same clock that drives the captured dancers.
  *
  * time: audio/animation time of the tick. position: playback position (counts since the first played count, before the
  * phase offset). figureCount: the 1-based count of the figure danced there (what CapturePlayback.countAt reports).
  * step: the step of the 8-count's eighth-note grid (0 = count 1, 1 = 1-and, ... 15 = 8-and), as in RhythmPatterns.
  */
final case class CaptureTick(time: Double, position: Double, figureCount: Int, step: Int):
  def onCount: Boolean = step % RhythmPatterns.StepsPerBeat == 0

/** A pattern hit placed on a capture tick. */
final case class CaptureHit(tick: CaptureTick, hit: Hit):
  def time: Double = tick.time

/** Rhythm and count voice for a captured figure, derived from its CapturePlayback (the same count clock that drives the
  * AnimationMixer): the figure counts of the ticks follow the controls (count range, loop/once, phase offset), so a
  * range 5-8 speaks "5, 6, 7, 8" and plays the clave of counts 5-8, and nothing sounds after a once-range has ended.
  */
object CaptureBeatSchedule:
  /** The instruments the spike viewer plays: the clave (son clave 2-3), the conga tumbao and the campana. */
  val SpikeInstruments: Set[Instrument] = Set(Instrument.Clave, Instrument.Conga, Instrument.Cowbell)

  def spikeHits(step: Int): Vector[Hit] = RhythmPatterns.byStep(step).filter(h => SpikeInstruments.contains(h.instrument))

  /** Every tick whose playback position lies in [fromPosition, untilPosition), timed on the playback's clock. */
  def ticksBetween(playback: CapturePlayback, fromPosition: Double, untilPosition: Double): Vector[CaptureTick] =
    if !(untilPosition > fromPosition) then Vector.empty
    else
      val captured = playback.captured
      val phase    = captured.controls.phaseOffset
      val spb      = RhythmPatterns.StepsPerBeat.toDouble
      val length   = captured.playedCounts.length.toDouble
      val first    = math.ceil((fromPosition + phase) * spb - 1e-9).toLong
      Iterator.iterate(first)(_ + 1)
        .map(k => k / spb - phase)
        .takeWhile(_ < untilPosition - 1e-9)
        .filter(p => captured.controls.loop || (p + phase >= -1e-9 && p + phase < length - 1e-9))
        .map { p =>
          val figurePosition = captured.playedCounts.first - 1 + captured.rangePositionAt(p)
          val step           = Math.floorMod(math.round(figurePosition * spb), RhythmPatterns.Steps.toLong).toInt
          CaptureTick(playback.timeOfPosition(p), p, captured.countAt(p), step)
        }
        .toVector

  /** The rhythm hits of the ticks. */
  def hits(ticks: Vector[CaptureTick], hitsOf: Int => Vector[Hit] = spikeHits): Vector[CaptureHit] =
    ticks.flatMap(t => hitsOf(t.step).map(CaptureHit(t, _)))

  /** The whole band of a step (every instrument; the mixer decides what is heard), for the main viewer. */
  def bandHits(step: Int): Vector[Hit] = RhythmPatterns.byStep(step)

  /** Ticks whose figure count differs from the count the playback shows at their time: 0 when audio and animation are
    * locked to the same count clock (the headless checks read it).
    */
  def lockErrors(playback: CapturePlayback, ticks: Vector[CaptureTick]): Int =
    ticks.count(t => playback.countAt(t.time + 1e-6) != t.figureCount)

  /** The metronome clicks of the ticks (on the counts only), on the capture's count clock: the same times and figure
    * counts as the spoken counts (voice), so a click and its word always fall together, also with a count range, bar,
    * once/loop or phase offset. The click's level follows the figure count: accented on 1 and 5, soft on 4 and 8.
    * beat is the playback position (what Retime uses to reschedule after a tempo change).
    */
  def clicks(ticks: Vector[CaptureTick]): Vector[Click] =
    ticks.filter(_.onCount).map { t =>
      val c = t.figureCount
      Click(t.time, math.round(t.position), c, c == 1 || c == 5)
    }

  /** The spoken counts of the ticks (on the counts only), in the given language. */
  def voice(ticks: Vector[CaptureTick], language: CountLanguage = CountLanguage.Default): Vector[VoiceEvent] =
    ticks.filter(_.onCount).map(t => VoiceEvent(t.time, math.round(t.position), t.figureCount, language))

/** Where the capture's audio scheduling has got to, in playback positions (like MusicCursor in beats): consecutive
  * windows never overlap or leave a gap, also when CapturePlayback.withBpm re-anchors the clock (the position stays
  * continuous). None: paused (nothing is scheduled); after Play scheduling starts at the current position.
  */
final case class CaptureAudioCursor(scheduledUntil: Option[Double] = None):
  def pump(playback: Option[CapturePlayback], now: Double,
      lookAhead: Double = MusicSchedule.LookAhead): (CaptureAudioCursor, Vector[CaptureTick]) =
    playback match
      case None => (CaptureAudioCursor(None), Vector.empty)
      case Some(p) =>
        val from  = scheduledUntil.getOrElse(p.countPositionAt(now))
        val until = p.countPositionAt(now + lookAhead)
        if until <= from then (CaptureAudioCursor(Some(from)), Vector.empty)
        else (CaptureAudioCursor(Some(until)), CaptureBeatSchedule.ticksBetween(p, from, until))

  def running: Boolean = scheduledUntil.isDefined
