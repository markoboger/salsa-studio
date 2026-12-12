package salsa.engine.music

/** Where a sound is actually HEARD, as opposed to where its file or envelope starts.
  *
  * Every sound is scheduled on the beat clock at the beat time t. The metronome click is the reference: its square
  * wave becomes audible about ClickOnset after t. A sample whose first 8-10 ms are silence (clave, cowbell, güiro,
  * bongos) would be heard that much later; a spoken word is heard at its vowel, not at the first breath noise. So
  * each sound is placed so that its audible onset coincides with the click's:
  *
  *  - samples: skip the leading silence (start the buffer at an offset) instead of scheduling the file at t;
  *  - the count voice: start the word earlier by its beat point (the vowel onset), see MaxVoiceAdvance;
  *  - synthesized voices: the measured onset of their envelopes (all under 1.5 ms).
  *
  * The detectors work on the decoded samples, so a replaced sample file is measured again, not mistrusted.
  */
object Onset:
  /** Audible onset of the metronome click after its scheduled time: the 2 ms exponential ramp of the square wave reaches
    * 5% of its peak after 1.2 - 1.3 ms (measured with an OfflineAudioContext render, accent and normal click).
    */
  val ClickOnset: Double = 0.0013

  /** A sample's onset is the first sample that reaches this share of the file's peak amplitude. */
  val Threshold: Double = 0.05

  /** The count voice never starts a word earlier than this before its beat (must stay below MusicSchedule.LookAhead,
    * which schedules ahead by that much, so the word can still be started in time).
    */
  val MaxVoiceAdvance: Double = 0.2

  /** First time (s) at which |x| reaches threshold * peak. 0 for silence. */
  def audibleOnset(x: Array[Float], sampleRate: Double, threshold: Double = Threshold): Double =
    var peak = 0.0
    var i    = 0
    while i < x.length do
      peak = math.max(peak, math.abs(x(i).toDouble)); i += 1
    if peak <= 0 then 0.0
    else
      val limit = threshold * peak
      var k     = 0
      while k < x.length && math.abs(x(k).toDouble) < limit do k += 1
      k / sampleRate

  /** Beat point of a spoken word (s): where the vowel starts. Speech is heard on the beat at its vowel, not at the
    * first consonant noise. Detected on the low-frequency energy (two one-pole low-passes at 700 Hz, 6 ms RMS windows,
    * hop 2 ms): the start of the first window that reaches 30% of the word's maximum. Fricatives (s, f, z) carry no
    * energy there, the vowel does.
    */
  def beatPoint(x: Array[Float], sampleRate: Double, share: Double = 0.3): Double =
    val a = math.exp(-2 * math.Pi * 700.0 / sampleRate)
    val y = new Array[Double](x.length)
    var y1 = 0.0
    var y2 = 0.0
    var i  = 0
    while i < x.length do
      y1 = (1 - a) * x(i) + a * y1
      y2 = (1 - a) * y1 + a * y2
      y(i) = y2
      i += 1
    val w   = math.max(1, math.round(sampleRate * 0.006).toInt)
    val hop = math.max(1, math.round(sampleRate * 0.002).toInt)
    val starts = (0 to math.max(0, x.length - w) by hop).toVector
    val rms = starts.map { s =>
      var sum = 0.0
      var j   = 0
      while j < w && s + j < y.length do
        sum += y(s + j) * y(s + j); j += 1
      math.sqrt(sum / w)
    }
    val mx = if rms.isEmpty then 0.0 else rms.max
    if mx <= 0 then 0.0
    else starts(rms.indexWhere(_ >= share * mx)) / sampleRate

  /** How a sample is started so its audible onset lands on the click's: wait delay seconds after t (when the sample's
    * onset is earlier than the click's), and/or skip offset seconds into the buffer (when it is later).
    */
  final case class Placement(delay: Double, offset: Double):
    /** Audible time of a sound with this onset, scheduled at t, started with this placement. */
    def audibleAt(t: Double, onset: Double): Double = t + delay + onset - offset

  def placement(onset: Double, reference: Double = ClickOnset): Placement =
    val shift = onset - reference
    if shift >= 0 then Placement(0.0, shift) else Placement(-shift, 0.0)

  /** Start time of a spoken word whose beat point is beatPoint, so that the beat point is heard with the click. */
  def voiceStart(beatTime: Double, beatPoint: Double): Double =
    beatTime + ClickOnset - math.min(math.max(beatPoint, 0.0), MaxVoiceAdvance)

  /** Audible onsets (s) of the synthesized voices at the start of their envelopes, measured with an OfflineAudioContext
    * (5% of peak; shell tick 0.09 ms, bass 1.0 - 1.2 ms depending on the note, piano chord 0.25 ms). Samples have no
    * entry: they are measured from their buffers.
    */
  def synthOnset(sound: Sound): Option[Double] = sound match
    case Sound.TimbalesShell => Some(0.0001)
    case Sound.BassTone      => Some(0.0011)
    case Sound.PianoTone     => Some(0.0003)
    case _                   => None
