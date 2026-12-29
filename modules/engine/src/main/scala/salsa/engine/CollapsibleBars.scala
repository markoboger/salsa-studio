package salsa.engine

/** The collapsible bars of the studio UI (for small screens such as an iPhone): Menu (the top bar), Sound (the band
  * strip: instruments, Music, Metronome, Count), Video (the capture / video bar), Steps (the bottom transport bar)
  * and Camera (the camera presets, in its own bar on the right side).
  *
  * On a narrow screen (phone layout) not all bars are open at once: by default all are collapsed, and opening one bar
  * collapses the others. On a wide screen the bars start open, as the layout was before, except Controls and Sound, which start collapsed; they fold
  * independently.
  */
enum UiBar:
  case Menu, Sound, Video, Steps, Camera, Controls

object CollapsibleBars:
  /** Label of the collapsed main menu button (Marko, 2026-12-27: the controls menu is called "Controls"). */
  /** Label of the collapsed main menu button (top bar). */
  val TopMenuLabel: String = "Menu"
  /** Label of the side Controls panel (Magnets, Edit Arms, Body, ...). */
  val MenuLabel: String = "Controls"
  /** Label of the audio menu button. */
  val SoundLabel: String = "Sound"

  /** Narrower than this (CSS px) is the phone layout. */
  val NarrowMaxWidth: Int = 700

  def isNarrow(width: Double): Boolean = width <= NarrowMaxWidth

  type State = Map[UiBar, Boolean]

  /** Controls and Sound start collapsed on every screen (Marko, 2026-12-29); the other bars start open on a wide screen. */
  val CollapsedByDefault: Set[UiBar] = Set(UiBar.Controls, UiBar.Sound)

  def defaultState(narrow: Boolean): State = UiBar.values.map(b => b -> (!narrow && !CollapsedByDefault.contains(b))).toMap

  def toggle(state: State, bar: UiBar, narrow: Boolean): State =
    val open = !state.getOrElse(bar, false)
    if narrow && open then UiBar.values.map(b => b -> (b == bar)).toMap
    else state.updated(bar, open)

  /** Click on "Salsa Studio" in the open menu closes it. */
  def closeMenu(state: State): State = state.updated(UiBar.Menu, false)
