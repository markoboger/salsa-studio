package salsa.dsl

/** A motion capture clip: an animated asset (GLB with one animation per dancer) recorded from a video.
  *
  * asset: path of the GLB relative to the web root. leaderAnimation / followerAnimation: the names of the dancers'
  * animations in the asset. durationSeconds: the length of the captured motion.
  */
final case class MotionClip(
    name: String,
    asset: String,
    durationSeconds: Double,
    leaderAnimation: String = "LeaderCapture",
    followerAnimation: String = "FollowerCapture"
):
  require(durationSeconds > 0, s"clip '${name}' needs a positive duration")

  /** The name of the animation that moves this dancer. */
  def animationOf(dancer: Dancer): String = if dancer == Dancer.Leader then leaderAnimation else followerAnimation

/** Where the counts of a figure lie in a captured clip.
  *
  * firstCountAt: clip time (s) of count 1. secondsPerCount: the dancers' tempo in the video (60 / bpm). counts: how many
  * counts of the clip are bound (the figure's counts). Count positions outside 0..counts wrap, so the captured bar loops.
  */
final case class CaptureBinding(clip: MotionClip, firstCountAt: Double, secondsPerCount: Double, counts: Int):
  require(secondsPerCount > 0, "secondsPerCount must be positive")
  require(counts > 0, "a binding needs at least one count")
  require(firstCountAt >= 0, "count 1 cannot lie before the clip start")
  require(
    firstCountAt + counts * secondsPerCount <= clip.durationSeconds + 1e-9,
    s"${counts} counts from ${firstCountAt}s at ${secondsPerCount}s per count do not fit into '${clip.name}' (${clip.durationSeconds}s)"
  )

  /** The tempo of the dancers in the video. */
  def sourceBpm: Double = 60.0 / secondsPerCount

  /** Clip time (s) of a count position: 0.0 is count 1, 1.0 count 2, ...; wraps after the bound counts. */
  def clipTimeAt(countPosition: Double): Double =
    val wrapped = ((countPosition % counts) + counts) % counts
    firstCountAt + wrapped * secondsPerCount

  /** The clip time of a 1-based count (1 = the first bound count). */
  def clipTimeOfCount(count: Int): Double = clipTimeAt((count - 1).toDouble)

  /** The binding shifted by whole counts in the clip (e.g. to start the loop on another bar of the video). */
  def shiftedBy(countsLater: Int): CaptureBinding = copy(firstCountAt = firstCountAt + countsLater * secondsPerCount)

object CaptureBinding:
  /** A binding from the dancers' tempo (bpm) in the video. */
  def atTempo(clip: MotionClip, firstCountAt: Double, sourceBpm: Double, counts: Int): CaptureBinding =
    require(sourceBpm > 0, "sourceBpm must be positive")
    CaptureBinding(clip, firstCountAt, 60.0 / sourceBpm, counts)

/** A figure whose dancers are shown with captured motion: the figure gives counts, name and timing; the clip gives the
  * bodies. The figure itself is unchanged, so its footwork, validation and timeline stay as written in the DSL.
  */
final case class CapturedFigure(figure: Figure, binding: CaptureBinding):
  require(
    binding.counts == figure.counts,
    s"binding of ${binding.counts} counts does not match '${figure.name}' (${figure.counts} counts)"
  )
  def name: String     = s"${figure.name} (captured: ${binding.clip.name})"
  def counts: Int      = figure.counts
  def clip: MotionClip = binding.clip

/** DSL syntax: BasicStep.figure(Closed).capturedFrom(clip, firstCountAt = 1.2, secondsPerCount = 0.43). */
extension (figure: Figure)
  def capturedFrom(clip: MotionClip, firstCountAt: Double, secondsPerCount: Double): CapturedFigure =
    CapturedFigure(figure, CaptureBinding(clip, firstCountAt, secondsPerCount, figure.counts))
