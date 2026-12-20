package salsa.engine

/** The pure model of the transport bar at the bottom of the screen: eight beat buttons, a fine scrubber over the
  * 8-count and a Play button. The browser only wires these functions to the DOM.
  *
  * Beats: the 8-count has beats 0 to 7 (beat k is the pose of count k+1, TimelinePlayer.poseAt shows it exactly on
  * whole beats). The scrubber spans [0, 8] in steps of 1/StepsPerBeat of a beat; beat 8 shows the same pose as
  * beat 0 (the cycle wraps). A beat button or the scrubber pauses playback at that beat; Play resumes from there.
  *
  * Looping: playback runs continuously and loops the 8-count (beats wrap); it never stops by itself, however many
  * 8-counts have passed. Only an explicit Stop ends it: requestStop schedules the end at the next rest beat (the
  * current 8-count is played out), after which the closing half step takes EndBeats and the transport is finished.
  * A beat button or the scrubber pauses and cancels a pending ending (Stop must be pressed again); Pause keeps it.
  *
  * @param playing whether the beat clock runs
  * @param beat    the paused beat (while playing the running clock is the truth; see advance)
  * @param endAt   the beat the closing step begins at once Stop was requested (None: no Stop pending)
  * @param capture the body model and capture controls (CaptureSettings); the default shows the procedural mannequins
  *                and leaves every other behaviour unchanged. With a capture model the beat is the position of the
  *                unified count clock of the captured figure (CapturePlayback), and there is no closing step.
  */
final case class Transport(playing: Boolean = false, beat: Double = 0.0, endAt: Option[Double] = None,
    capture: CaptureSettings = CaptureSettings.Default):

  /** Play: resumes from the current beat. */
  def play: Transport = copy(playing = true)

  /** Pause at the given beat (normally the beat the clock has reached). */
  def pauseAt(at: Double): Transport = copy(playing = false, beat = at)

  /** Play/Pause toggle; the current beat is the clock's beat when it is running. */
  def toggle(currentBeat: Double): Transport = if playing then pauseAt(currentBeat) else play

  /** Arrow-key stepping (Transport.stepBeat): pauses at the stepped beat. */
  def stepFrom(currentBeat: Double, step: Transport.BeatStep, loopCounts: Double = Transport.Counts.toDouble): Transport =
    copy(playing = false, beat = Transport.stepBeat(currentBeat, step, loopCounts), endAt = None)

  /** A beat button (count 1 to 8): pauses exactly on that count's pose. */
  def goToCount(count: Int): Transport = copy(playing = false, beat = Transport.beatOfCount(count), endAt = None)

  /** The scrubber moved to a slider value: pauses at that beat. */
  def scrubTo(sliderValue: Double): Transport = copy(playing = false, beat = Transport.beatOfSlider(sliderValue), endAt = None)

  /** Stop: plays out the current 8-count, then the closing step. endBeatAfter is TimelinePlayer.endBeatAfter. A second
    * request while one is pending keeps the first.
    */
  def requestStop(endBeatAfter: Double => Double): Transport =
    if endAt.isDefined then this else copy(endAt = Some(endBeatAfter(math.max(beat, 0.0))))

  /** The closing step is over (only ever true after an explicit Stop): the dance has ended. */
  def finished(endBeats: Double): Boolean = Transport.endingDone(endAt, beat, endBeats)

  /** While playing the beat follows the clock; while paused it does not move. */
  def advance(clockBeat: Double): Transport = if playing then copy(beat = clockBeat) else this

  /** New capture settings. Entering a capture model from the mannequins starts at the first count of the range
    * (the mannequins' lead-in beat has no meaning there) and cancels a pending closing step; other changes keep the beat.
    */
  def withCapture(next: CaptureSettings): Transport =
    val entering = !capture.active && next.active
    val leaving  = capture.active && !next.active
    copy(capture = next,
      beat = if entering && beat < 0 then 0.0 else beat,
      endAt = if entering || leaving then None else endAt)

  /** The captured count shown at the current beat (the capture's own counting: range, phase, once). */
  def captureCountAt(captured: salsa.dsl.CapturedFigure): Int = captured.countAt(beat)

  /** A capture played once has reached the end of its range (it holds the range's last pose). */
  def captureFinished(captured: salsa.dsl.CapturedFigure): Boolean = capture.active && captured.isFinishedAt(beat)

object Transport:
  /** Counts (beat buttons) in the 8-count. */
  val Counts: Int = 8

  /** Scrubber resolution: slider steps per beat (1/100 beat). */
  val StepsPerBeat: Int = 100

  /** Largest slider value: slider 8 = count 8 landed (beat 7). */
  val SliderMax: Int = Counts * StepsPerBeat

  /** The beat of a count button: count 1 is beat 0, count 8 is beat 7. */
  def beatOfCount(count: Int): Double =
    require(count >= 1 && count <= Counts, s"count must be 1..$Counts, was $count")
    (count - 1).toDouble

  /** Slider position s (0..8) shows timeline beat s - 1: slider 0 is the closed stance before any movement
    * (the lead-in beat -1), slider n is where count n has landed (beat n-1), slider 8 is count 8 (beat 7).
    * Between slider 0 and 1 the opening half step from the closed stance into the rest stance happens.
    */
  val LeadInBeats: Double = 1.0

  /** The slider position (0..8) of a slider value (clamped, rounded to a whole step). */
  def positionOfSlider(sliderValue: Double): Double =
    val v = if sliderValue.isNaN then 0 else math.max(0, math.min(SliderMax, math.round(sliderValue).toInt))
    v.toDouble / StepsPerBeat

  /** The slider value (clamped to 0..SliderMax, rounded to a whole step) as a timeline beat: position - 1. */
  def beatOfSlider(sliderValue: Double): Double = positionOfSlider(sliderValue) - LeadInBeats

  /** The slider value that shows a beat: position = beat + 1, rounded to a step.
    * The lead-in (beat -1 to 0) is slider 0 to 1; before it, slider 0. Later 8-counts are wrapped into the first.
    * After count 8 (beat 7) the loop goes on to the next count 1 (beat 8 = beat 0) without returning to the closed
    * stance, so from beat 7 up to the next count 1 the slider stays at 8 and then continues from 1.
    */
  def sliderOfBeat(beat: Double): Int =
    if beat.isNaN || beat <= -LeadInBeats then 0
    else if beat < 0 then math.round((beat + LeadInBeats) * StepsPerBeat).toInt
    else
      val wrapped = ((beat % Counts) + Counts) % Counts
      if wrapped >= Counts - 1 then SliderMax
      else math.round((wrapped + LeadInBeats) * StepsPerBeat).toInt

  /** The count (1..8) whose pose a beat shows or is leading into; None in the lead-in before count 1. */
  def countAt(beat: Double): Option[Int] =
    if beat.isNaN || beat < 0 then None else Some(ClickTrack.countOf(math.floor(beat).toLong))

  /** The dance is over when, and only when, a Stop was requested and its closing step (endBeats long) has run. */
  def endingDone(endAt: Option[Double], beat: Double, endBeats: Double): Boolean =
    endAt.exists(e => beat >= e + endBeats)

  /** The scrubber readout: the slider position, 0.00 at the closed stance and 8.00 at count 8 (two decimals). */
  def readout(beat: Double): String =
    val b     = if beat.isNaN then 0.0 else math.max(0.0, math.min(Counts.toDouble, beat))
    val cents = math.round(b * StepsPerBeat).toInt
    s"${cents / StepsPerBeat}.${"%02d".format(cents % StepsPerBeat)}"

  /** The beat to SHOW at audio time audioNow. A click scheduled at clock time t is heard at t + outputLatency, so the
    * picture shows the beat that is being heard now: audioNow - outputLatency on the clock. Then the foot lands exactly
    * when its beat sounds, whatever the device latency (built-in speakers: a few ms, Bluetooth: more). Negative or
    * NaN latencies count as 0; at most MaxOutputLatency is compensated.
    */
  def visualBeat(clock: BeatClock, audioNow: Double, outputLatency: Double): Double =
    val l = if outputLatency.isNaN then 0.0 else math.max(0.0, math.min(MaxOutputLatency, outputLatency))
    clock.beatAt(audioNow - l)

  /** The largest output latency (seconds) the picture compensates. */
  val MaxOutputLatency: Double = 0.5

  /** The tempo presets of the speed control (BPM), as given by Marko. */
  val BpmPresets: Vector[Double] = Vector(100, 140, 180)

  /** Tempo slider and presets stay in sync: the slider shows the tempo (clamped to the tempo range). */
  def sliderBpm(bpm: Double): Double = Tempo.clamp(bpm)

  /** A preset is highlighted only when the tempo equals it exactly. */
  def presetHighlighted(preset: Double, bpm: Double): Boolean = preset == bpm

  /** The preset shown as selected for a tempo: the tempo itself if it is a preset, else the closest preset. */
  def presetFor(bpm: Double): Double =
    if BpmPresets.contains(bpm) then bpm else BpmPresets.minBy(p => math.abs(p - bpm))

  /** Seconds from beat 0 at a tempo (the BeatClock's time axis starting at 0). */
  def secondsOfBeat(beat: Double, bpm: Double): Double = BeatClock(bpm, 0.0, 0.0).timeOf(beat)

  /** Stepping through the figure with the arrow keys (paused, silent): whole beats snap to the next / previous FULL beat
    * (from 2.3: forward 3, back 2), quarter steps move by 0.25 on the quarter grid (from 2.3: forward 2.5, back 2.25).
    */
  enum BeatStep:
    case NextBeat, PreviousBeat, QuarterForward, QuarterBack

  /** One step on a grid of size g within the 8-count, wrapping (beat 8 is beat 0; back from 0 is the end of the
    * 8-count). From the lead-in (beat < 0): forward goes on in the lead-in up to beat 0, back wraps to the end.
    */
  def stepBeat(beat: Double, step: BeatStep, loopCounts: Double = Counts.toDouble): Double =
    val eps = 1e-9
    val L = math.max(1.0, loopCounts)
    val (g, dir) = step match
      case BeatStep.NextBeat       => (1.0, 1)
      case BeatStep.PreviousBeat   => (1.0, -1)
      case BeatStep.QuarterForward => (0.25, 1)
      case BeatStep.QuarterBack    => (0.25, -1)
    def wrap(b: Double) = { val w = ((b % L) + L) % L; if w > L - eps then 0.0 else w }
    val b = if beat.isNaN then -LeadInBeats else beat
    val next =
      if dir > 0 then (math.floor(b / g + eps) + 1) * g
      else (math.ceil(b / g - eps) - 1) * g
    if b < 0 then
      if dir > 0 then math.min(0.0, next) // through the lead-in to count 1
      else wrap(L - g)                    // back from the lead-in: the end of the loop
    else if next < 0 then wrap(L - g)
    else wrap(next)

  /** The step of an arrow key: Right / Down forward one beat, Left / Up back one beat; with Shift, Left / Right are
    * quarter-beat steps. None for other keys.
    */
  def stepForKey(key: String, shift: Boolean): Option[BeatStep] = key match
    case "ArrowRight" => Some(if shift then BeatStep.QuarterForward else BeatStep.NextBeat)
    case "ArrowLeft"  => Some(if shift then BeatStep.QuarterBack else BeatStep.PreviousBeat)
    case "ArrowDown"  => Some(BeatStep.NextBeat)
    case "ArrowUp"    => Some(BeatStep.PreviousBeat)
    case _            => None
