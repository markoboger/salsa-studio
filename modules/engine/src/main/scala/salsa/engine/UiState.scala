package salsa.engine

import salsa.dsl.*

/** The selections of the control panel and what is shown: a pure model, so Play, Stop and the selectors can be
  * tested without the browser.
  *
  *  - position: the position chosen in the dropdown (None: "Play figure"). It stays selected while dancing.
  *  - dancing: the figure is being danced (playing or paused) instead of the static pose being shown.
  *  - origin: the position the current dance was started from; Stop returns to its static pose.
  */
final case class UiState(
    position: Option[Position] = None,
    figure: String = "",
    planes: HandPlanes = HandPlanes.Auto,
    heels: CoupleHeels = CoupleHeels.Flat,
    visibility: DancerVisibility = DancerVisibility.Default,
    timing: Timing = Timing.On1,
    bpm: Double = Tempo.Default,
    dancing: Boolean = false,
    origin: Option[Position] = None,
    playing: Boolean = false
):
  /** The static pose shown, if any (None: the figure is danced). */
  def staticView: Option[Position] = if dancing then None else position

  /** The position the dance is danced from, if it was started from a static pose. */
  def danceFrom: Option[Position] = if dancing then origin else None

  /** The position the dropdown shows: the selection, also while dancing. */
  def dropdownPosition: Option[Position] = position

/** Pure transitions of the control panel. None of them changes a selection that the user did not change. */
object UiState:

  /** Play pressed. From a displayed static pose the dance starts from it; otherwise play/pause toggles. */
  def play(s: UiState): UiState =
    if s.playing then s.copy(playing = false) // pause keeps everything
    else if !s.dancing && s.position.isDefined then s.copy(dancing = true, origin = s.position, playing = true)
    else s.copy(playing = true)

  /** A beat button or the scrubber: playback is paused. From a displayed static pose the dance starts from it (paused),
    * like Play does, so the beat's pose of the dance is shown; Stop then returns to the static pose.
    */
  def pause(s: UiState): UiState =
    if s.playing then s.copy(playing = false)
    else if !s.dancing && s.position.isDefined then s.copy(dancing = true, origin = s.position)
    else s

  /** Stop: halt, and return to the static pose the dance began from (its selection stays). */
  def stop(s: UiState): UiState =
    s.origin match
      case Some(p) if s.dancing => s.copy(playing = false, dancing = false, origin = None, position = Some(p))
      case _                    => s.copy(playing = false)

  /** The position dropdown: Some shows that static pose (pausing playback), None returns to the plain figure. */
  def selectPosition(s: UiState, p: Option[Position]): UiState =
    val paused = if p.isDefined then s.copy(playing = false) else s
    if p.isEmpty then paused.copy(position = None, dancing = false, origin = None)
    else paused.copy(position = p, dancing = false, origin = None)

  def selectFigure(s: UiState, name: String): UiState = s.copy(figure = name)
  def setPlane(s: UiState, hand: Hand, plane: Option[HandPlane]): UiState = s.copy(planes = s.planes.updated(hand, plane))
  def setHeels(s: UiState, d: Dancer, h: FootHeels): UiState = s.copy(heels = s.heels.updated(d, h))
  def setVisibility(s: UiState, v: DancerVisibility): UiState = s.copy(visibility = v)
  def setTiming(s: UiState, t: Timing): UiState = s.copy(timing = t)
  def setBpm(s: UiState, b: Double): UiState = s.copy(bpm = b)
