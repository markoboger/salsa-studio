package salsa.engine

/** Layout of the top bar (the panel at the top left): one horizontal row, left to right.
  * The hand plane and heel controls were only for testing and are not part of the bar any more.
  */
object TopBar:

  /** An item of the top bar. The label is the accessible name; the visible texts of the controls stay as they are. */
  enum Item(val label: String):
    case Title      extends Item("Salsa Studio")
    /** The Style tag filter (All styles, Cuban, Linear, ON1), in the first slot after the title. It replaced the
      * On1 / On2 timing selector (Marko, 2026-12-27); the timing stays On1 unless a saved state says otherwise.
      */
    case Timing     extends Item("Style")
    /** The position selector ("Positionen"). */
    case Position   extends Item("Position")
    /** The hand hold selector ("Handhaltung"), between Position and Step. */
    case HandHold   extends Item("Handhaltung")
    /** The figure selector ("Steps"). */
    case Figure     extends Item("Step")
    /** The direction of the Koordination (in place, Adelante, Atras), right after the figure selector. */
    case Travel     extends Item("Richtung")
    /** "Video": the individual recorded clip (or figure option under the hand hold, FigureTree), the last dropdown of
      * the main menu, after all filter dropdowns (Marko, 2026-12-27: it was "Figur", a duplicate of the Figure tag filter).
      */
    case Variation  extends Item("Video")
    /** "Tags": opens the multi-tag filter popover (ClipTags), right after the Figure dropdown. */
    case Tags       extends Item("Tags")
    /** Tag facet dropdowns of the main menu (ClipTags), right after Tags: Style, Level, Figure, Element, Position. */
    case TagLevel    extends Item("Level")
    case TagFigure   extends Item("Figure")
    case TagElement  extends Item("Element")
    case TagPosition extends Item("Position")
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
    Vector(Item.Title, Item.Timing, Item.TagLevel, Item.Position, Item.HandHold,
      Item.TagFigure, Item.TagElement, Item.Variation, Item.Visibility, Item.Camera, Item.Edit)

  /** The small captions above the controls (English); items without one get none. */
  def caption(item: Item): Option[String] = item match
    case Item.Timing    => Some("Style")
    case Item.Position  => Some("Position")
    case Item.HandHold  => Some("Handholds")
    case Item.Figure    => Some("Steps")
    case Item.Variation => Some("Video")
    case Item.Tags      => Some("Tags")
    case Item.TagLevel    => Some("Level")
    case Item.TagFigure   => Some("Figure")
    case Item.TagElement  => Some("Element")
    case Item.TagPosition => Some("Position")
    case Item.Travel    => Some("Variant")
    case _              => None

  /** The option labels of the "Style" dropdown (the values stay On1 / On2). */
  def timingLabel(t: salsa.dsl.Timing): String = t match
    case salsa.dsl.Timing.On1 => "On One"
    case salsa.dsl.Timing.On2 => "On Two"

  /** Controls that were removed from the top bar (testing only). */
  val RemovedControls: Vector[String] = Vector("Hand planes", "Leader heels", "Follower heels")
