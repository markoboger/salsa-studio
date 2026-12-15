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
    /** Small play icon button right after the direction selector; same action as the bottom Play button. */
    case Play       extends Item("Play")
    /** Which dancers are shown: Both, Leader, Follower. */
    case Visibility extends Item("Visible dancers")
    /** "Ansicht": the camera presets (CameraPreset: Standard, Von oben, Seitenansicht, over the shoulders), after the
      * visibility group.
      */
    case Camera     extends Item("Ansicht")
    /** "Edit": the footprint edit mode (drag and turn the footprints on the floor), at the right end of the row. */
    case Edit       extends Item("Edit")

  /** The items in display order, left to right. */
  val Items: Vector[Item] =
    Vector(Item.Title, Item.Timing, Item.Position, Item.HandHold, Item.Variation, Item.Figure, Item.Travel, Item.Play, Item.Visibility, Item.Camera, Item.Edit)

  /** Controls that were removed from the top bar (testing only). */
  val RemovedControls: Vector[String] = Vector("Hand planes", "Leader heels", "Follower heels")
