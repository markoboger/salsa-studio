package salsa.engine

import salsa.dsl.{HandHold, Position}

/** The "Handhaltung" dropdown of the top bar: which hand hold is selected. Selection only for now; it does not
  * change the animation yet. The cases are the existing English-named salsa.dsl.HandHold values; the German labels
  * are shown in the UI. The value is the English case name (as for the other dropdowns).
  */
object HandHoldChoice:

  /** The options in display order, with their German labels. */
  val Options: Vector[(HandHold, String)] = Vector(
    HandHold.LeftRight         -> "links-rechts",
    HandHold.RightLeft         -> "rechts-links",
    HandHold.RightRight        -> "rechts-rechts",
    HandHold.LeftLeft          -> "links-links",
    HandHold.BothHands         -> "beide Hände",
    HandHold.CrossHandsRightUp -> "über Kreuz rechts oben",
    HandHold.CrossHandsLeftUp  -> "über Kreuz links oben"
  )

  /** The first option. */
  val Default: HandHold = Options.head._1

  def label(h: HandHold): String = Options.collectFirst { case (o, l) if o == h => l }.getOrElse(h.toString)

  /** The stored value of a hold (its English case name). */
  def value(h: HandHold): String = h.toString

  /** Parses a stored value or a label; None for anything that is not one of the seven options. */
  def parse(raw: String): Option[HandHold] =
    Options.collectFirst { case (o, l) if value(o) == raw || l == raw => o }

  /** The dropdown can be used only while the Position dropdown shows Open. */
  def isAvailable(position: Option[Position]): Boolean = position.contains(Position.Open)

  /** The select's disabled state for the chosen position. */
  def isDisabled(position: Option[Position]): Boolean = !isAvailable(position)
