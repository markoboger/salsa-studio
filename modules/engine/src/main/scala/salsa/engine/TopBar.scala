package salsa.engine

/** Layout of the top bar (the panel at the top left): one horizontal row, left to right.
  * The hand plane and heel controls were only for testing and are not part of the bar any more.
  */
object TopBar:

  /** An item of the top bar. The label is the accessible name; the visible texts of the controls stay as they are. */
  enum Item(val label: String):
    case Title      extends Item("Salsa Studio")
    /** The On1 / On2 timing selector. */
    case Timing     extends Item("On One")
    /** The position selector ("Positionen"). */
    case Position   extends Item("Position")
    /** The hand hold selector ("Handhaltung"), between Position and Step. */
    case HandHold   extends Item("Handhaltung")
    /** The figure selector ("Steps"). */
    case Figure     extends Item("Step")
    /** The direction of the Koordination (in place, Adelante, Atras), right after the figure selector. */
    case Travel     extends Item("Richtung")
    /** "Figur": the figure option under the hand hold (FigureTree), right after Handhaltung; only in Open. */
    case Variation  extends Item("Figur")
    /** "Tags": opens the multi-tag filter popover (ClipTags), right after the Figure dropdown. */
    case Tags       extends Item("Tags")
    /** Which dancers are shown: Both, Leader, Follower. */
    case Visibility extends Item("Visible dancers")
    /** "Camera": the camera presets as one row of radio buttons (CameraPreset.Radios: Standard, Top, Side, Leader,
      * Follower), after the visibility group; a manual camera move deselects them all.
      */
    case Camera     extends Item("Camera")
    /** "Edit": the footprint edit mode (drag and turn the footprints on the floor), at the right end of the row. */
    case Edit       extends Item("Edit")

  /** The items in display order, left to right. */
  val Items: Vector[Item] =
    Vector(Item.Title, Item.Timing, Item.Position, Item.HandHold, Item.Variation, Item.Tags, Item.Figure, Item.Travel, Item.Visibility, Item.Camera, Item.Edit)

  /** The small captions above the controls (English); items without one get none. */
  def caption(item: Item): Option[String] = item match
    case Item.Timing    => Some("Style")
    case Item.Position  => Some("Position")
    case Item.HandHold  => Some("Handholds")
    case Item.Figure    => Some("Steps")
    case Item.Variation => Some("Figure")
    case Item.Tags      => Some("Tags")
    case Item.Travel    => Some("Variant")
    case _              => None

  /** The option labels of the "Style" dropdown (the values stay On1 / On2). */
  def timingLabel(t: salsa.dsl.Timing): String = t match
    case salsa.dsl.Timing.On1 => "On One"
    case salsa.dsl.Timing.On2 => "On Two"

  /** Controls that were removed from the top bar (testing only). */
  val RemovedControls: Vector[String] = Vector("Hand planes", "Leader heels", "Follower heels")
