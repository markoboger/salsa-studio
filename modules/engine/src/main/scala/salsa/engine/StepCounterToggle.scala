package salsa.engine

/** The large step counter in the top right is the single play/pause toggle of the studio (it replaces the former
  * two Play buttons and the Stop button). Before the count number it shows a play triangle while paused and two
  * vertical pause bars while playing.
  */
object StepCounterToggle:

  /** The icon shown before the count number. */
  enum Icon:
    case PlayTriangle, PauseBars

  def icon(playing: Boolean): Icon = if playing then Icon.PauseBars else Icon.PlayTriangle

  /** Accessible name and tooltip: what a click does next. */
  def label(playing: Boolean): String = if playing then "Pause" else "Play"

  /** aria-pressed: true while the dance plays. */
  def pressed(playing: Boolean): Boolean = playing

  /** A click toggles playback. */
  def click(playing: Boolean): Boolean = !playing
