package salsa.engine.music

import salsa.engine.{BeatClock, ClickTrack}

/** The count voice: which of the counts 1..8 are spoken, and whether the voice is on at all (master).
  * Default: 4 and 8 off, the others on; master off. Any combination of the eight toggles works.
  */
final case class CountVoice(enabled: Set[Int] = CountVoice.DefaultEnabled, masterOn: Boolean = false,
    language: CountLanguage = CountLanguage.Default):
  require(enabled.forall(c => c >= 1 && c <= 8), s"counts must be 1..8, was $enabled")

  def isEnabled(count: Int): Boolean = enabled.contains(count)

  /** The voice speaks this count: the master is on and the count's toggle is on. */
  def speaks(count: Int): Boolean = masterOn && enabled.contains(count)

  def toggleCount(count: Int): CountVoice =
    require(count >= 1 && count <= 8, s"count must be 1..8, was $count")
    copy(enabled = if enabled.contains(count) then enabled - count else enabled + count)

  def toggleMaster: CountVoice = copy(masterOn = !masterOn)

  /** Another count language; counts, master and timing stay as they are (only the clips of later words change). */
  def withLanguage(l: CountLanguage): CountVoice = copy(language = l)

  /** Target of the voice's master gain (0 or 1); the master switches with a soft fade. */
  def masterGain: Double = if masterOn then 1.0 else 0.0

object CountVoice:
  val DefaultEnabled: Set[Int] = Set(1, 2, 3, 5, 6, 7)
  val Default: CountVoice      = CountVoice()

  /** The spoken words (the voice will be German; the source is not chosen yet). */
  val Words: Vector[String] = Vector("eins", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht")
  def word(count: Int): String = Words(count - 1)

/** One spoken count placed on the audio clock. time is the beat time from the shared beat clock. */
final case class VoiceEvent(time: Double, beat: Long, count: Int, language: CountLanguage = CountLanguage.Default)

/** Scheduling of the count voice on the same beat times as the metronome clicks: the beats come from
  * ClickTrack (the shared beat-time source), so the spoken count's beat is exactly the click's beat, and follows any
  * timing fix made there. The player then starts the word early by its beat point (Onset.voiceStart) so the vowel,
  * not the first noise, is heard with the click. Windows are in beats (eventsBetweenBeats), like the band's and the
  * click track's; eventsBetween (windows in seconds) is kept for tests of the beat times.
  */
object CountVoiceSchedule:
  /** The spoken counts among the beats in [from, until) (audio time). */
  def eventsBetween(clock: BeatClock, from: Double, until: Double, voice: CountVoice): Vector[VoiceEvent] =
    if !(until > from) then Vector.empty
    else
      ClickTrack.clicksBetween(clock, from, until)
        .filter(c => voice.speaks(c.count))
        .map(c => VoiceEvent(c.time, c.beat, c.count, voice.language))

  /** The spoken counts among the beats in [fromBeat, untilBeat): windows in beats, like the band and the clicks. */
  def eventsBetweenBeats(clock: BeatClock, fromBeat: Double, untilBeat: Double, voice: CountVoice): Vector[VoiceEvent] =
    ClickTrack.clicksBetweenBeats(clock, fromBeat, untilBeat)
      .filter(c => voice.speaks(c.count))
      .map(c => VoiceEvent(c.time, c.beat, c.count, voice.language))

/** Where the voice scheduling has got to: the beat up to which words are scheduled, like the band's MusicCursor and the
  * click track's ClickCursor (same windows, so the three never disagree about a beat).
  * Paused / stopped (no clock): nothing scheduled. Play: starts at the clock's start beat, so after a seek the voice
  * resumes from the new beat. Tempo change: the clock is re-anchored with the beat continuous; the beat is neither
  * repeated nor skipped, words already scheduled keep their times, later ones follow the new tempo.
  */
final case class VoiceCursor(scheduledUntil: Option[Double] = None, run: Long = 0):
  /** playRun numbers the Plays: a pump with another number than the cursor's starts a new run from scratch (nothing of the
    * previous run's schedule is carried over, even if no pump saw the pause in between); the same number continues.
    */
  def pump(clock: Option[BeatClock], now: Double, voice: CountVoice,
      lookAhead: Double = MusicSchedule.LookAhead, playRun: Long = run): (VoiceCursor, Vector[VoiceEvent]) =
    if playRun != run then VoiceCursor(None, playRun).pump(clock, now, voice, lookAhead, playRun)
    else clock match
      case None => (VoiceCursor(None, run), Vector.empty)
      case Some(c) =>
        val from  = scheduledUntil.getOrElse(math.max(c.anchorBeat, c.beatAt(now)))
        val until = c.beatAt(now + lookAhead)
        if until <= from then (VoiceCursor(Some(from), run), Vector.empty)
        else (VoiceCursor(Some(until), run), CountVoiceSchedule.eventsBetweenBeats(c, from, until, voice))

  def running: Boolean = scheduledUntil.isDefined

  /** After a tempo change: continue from the given beat (see Retime). */
  def resume(from: Option[Double]): VoiceCursor = VoiceCursor(from, run)
