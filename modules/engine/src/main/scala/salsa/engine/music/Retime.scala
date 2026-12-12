package salsa.engine.music

/** A tempo change while playing: what is already scheduled keeps the old tempo. Within the look-ahead that can leave a
  * seam of up to look-ahead * (tempo ratio) seconds between two beats, so the audio layer cancels every sound that has
  * not started yet and schedules it again from the new clock (the beat is continuous, only its time changes). Clicks,
  * band and count voice all do the same, which is what keeps them together through the change.
  *
  * Sounds that have already started are left alone (a ringing conga, a word whose consonant is already playing); the
  * cancelled ones are always later beats than the started ones (start times grow with the beat), so rescheduling
  * from the earliest cancelled beat neither repeats nor drops a beat.
  */
object Retime:
  /** A sound handed to the audio layer: its beat on the clock and the audio time it starts at. */
  final case class Scheduled(beat: Double, start: Double)

  /** The sounds that have not started at now: to be cancelled. */
  def notStarted(pending: Iterable[Scheduled], now: Double): Vector[Scheduled] =
    pending.iterator.filter(_.start > now).toVector

  /** Where scheduling resumes after the cancellation: the earliest cancelled beat (or unchanged if nothing was
    * cancelled). A cancelled beat whose new time has already passed is played at once (a few ms late) rather than lost.
    */
  def resumeFrom(scheduledUntil: Option[Double], cancelled: Iterable[Scheduled]): Option[Double] =
    if cancelled.isEmpty then scheduledUntil
    else
      val first = cancelled.iterator.map(_.beat).min
      Some(scheduledUntil.fold(first)(u => math.min(u, first)))
