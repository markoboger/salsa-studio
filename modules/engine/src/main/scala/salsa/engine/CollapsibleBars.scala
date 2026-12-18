package salsa.engine

/** The collapsible bars of the studio UI (for small screens such as an iPhone): Menu (the top bar), Sound (the band
  * strip: instruments, Music, Metronome, Count), Video (the capture / video bar), Steps (the bottom transport bar)
  * and Camera (the camera presets, in its own bar on the right side).
  *
  * On a narrow screen (phone layout) not all bars are open at once: by default all are collapsed, and opening one bar
  * collapses the others. On a wide screen the bars start open, as the layout was before, and fold independently.
  */
enum UiBar:
  case Menu, Sound, Video, Steps, Camera

object CollapsibleBars:
  /** Narrower than this (CSS px) is the phone layout. */
  val NarrowMaxWidth: Int = 700

  def isNarrow(width: Double): Boolean = width <= NarrowMaxWidth

  type State = Map[UiBar, Boolean]

  def defaultState(narrow: Boolean): State = UiBar.values.map(b => b -> !narrow).toMap

  def toggle(state: State, bar: UiBar, narrow: Boolean): State =
    val open = !state.getOrElse(bar, false)
    if narrow && open then UiBar.values.map(b => b -> (b == bar)).toMap
    else state.updated(bar, open)

  /** Click on "Salsa Studio" in the open menu closes it. */
  def closeMenu(state: State): State = state.updated(UiBar.Menu, false)
