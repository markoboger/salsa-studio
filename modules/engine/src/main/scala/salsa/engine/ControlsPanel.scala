package salsa.engine

/** Layout rules of the side "Controls" bar (Magnets, Edit Arms, Figur verschieben, ...).
  *
  * Marko, 2026-12-27: the footprint "Edit" button is gone; "Figur verschieben" with its move buttons is directly
  * accessible in the Controls bar, and the Pivot buttons of the former edit hint are not needed.
  */
object ControlsPanel:
  /** Sections of the Controls bar, top to bottom (after the "Controls" toggle). */
  val Sections: Vector[String] = Vector("magnets", "move", "arms", "visibility", "edit", "video", "body")

  /** No separate "Edit" button in the Controls bar any more. */
  val HasEditButton: Boolean = false

  /** The inline Pivot editor buttons (-360 ... +360, Clear, angle input) are not shown. */
  val HasPivotButtons: Boolean = false

  /** Label of the "Figur verschieben" on/off switch (same pattern as "Edit Arms: On / Off"). */
  def moveFigureLabel(on: Boolean): String = if on then "Figur verschieben: An" else "Figur verschieben: Aus"

  /** The move buttons (Leader / Follower chips, resets, arrows) show while the switch is on. */
  def moveButtonsVisible(switchOn: Boolean, supported: Boolean): Boolean = switchOn && supported

  /** The Controls bar has its own switch for dragging floor footprints (formerly only via the "Edit" button). */
  val HasFootprintMoveToggle: Boolean = true

  /** Label of the "Fu\u00dfspuren verschieben" on/off switch (same pattern as "Figur verschieben: Aus / An"). */
  def moveFootprintsLabel(on: Boolean): String =
    if on then "Fu\u00dfspuren verschieben: An" else "Fu\u00dfspuren verschieben: Aus"

  /** "Zur\u00fccksetzen" (drops this figure's footprint edits) shows only while footprint moving is on. */
  def footprintResetVisible(switchOn: Boolean): Boolean = switchOn
