package salsa.engine

/** The "Bar" button in the bottom step bar, before the counts 1-8 (migrated from the "Bar" dropdown of the video /
  * capture bar). It switches the bar selection on and off per step (figure):
  *  - on:  one 8-count bar is played (the bar chosen last, bar 1 at first), as the old Bar dropdown did;
  *  - off: the whole clip is played (the full-clip default).
  * A second click while on, on a clip with several bars, goes to the next bar; after the last bar the button goes off.
  * Default: off for steps that have a video (BasicStep, Crossbody Lead); steps without a video have only one bar.
  */
object BarButton:
  val VideoSteps: Set[String] = Set("BasicStep", "Crossbody Lead")

  def hasVideo(step: String): Boolean = VideoSteps.contains(step)

  /** Default state of the button for a step. */
  def defaultOn(step: String): Boolean = !hasVideo(step)

  /** Bars the button can choose for a step: steps without a video have only one bar. */
  def bars(step: String, clipBars: Int): Int = if hasVideo(step) then math.max(1, clipBars) else 1

  /** Next (on, bar) after a click. */
  def click(on: Boolean, bar: Int, bars: Int): (Boolean, Int) =
    val n = math.max(1, bars)
    if !on then (true, math.max(1, math.min(bar, n)))
    else if bar < n then (true, bar + 1)
    else (false, 1)

  /** Button text: "Bar", or "Bar n" while on for a clip with several bars. */
  def label(on: Boolean, bar: Int, bars: Int): String = if on && bars > 1 then s"Bar $bar" else "Bar"
