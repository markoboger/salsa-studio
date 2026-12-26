package salsa.engine

import salsa.dsl.{HandHold, Position}

/** The "Handhaltung" dropdown of the top bar: which hand hold is selected. Selection only for now; it does not
  * change the animation yet. The cases are the existing English-named salsa.dsl.HandHold values; the German labels
  * are shown in the UI. The value is the English case name (as for the other dropdowns).
  */
object HandHoldChoice:

  /** The options in display order, with their English labels. */
  val Options: Vector[(HandHold, String)] = Vector(
    HandHold.LeftRight         -> "Left–Right",
    HandHold.RightLeft         -> "Right–Left",
    HandHold.RightRight        -> "Right–Right",
    HandHold.LeftLeft          -> "Left–Left",
    HandHold.BothHands         -> "Both Hands",
    HandHold.CrossHandsRightUp -> "Cross Hands (Right Up)",
    HandHold.CrossHandsLeftUp  -> "Cross Hands (Left Up)"
  )

  /** The first option. */
  val Default: HandHold = Options.head._1

  def label(h: HandHold): String = Options.collectFirst { case (o, l) if o == h => l }.getOrElse(h.toString)

  /** The stored value of a hold (its English case name). */
  def value(h: HandHold): String = h.toString

  /** The German labels used before the English renaming; still accepted when parsing saved or imported data. */
  val LegacyLabels: Map[String, HandHold] = Map(
    "links-rechts" -> HandHold.LeftRight, "rechts-links" -> HandHold.RightLeft,
    "rechts-rechts" -> HandHold.RightRight, "links-links" -> HandHold.LeftLeft,
    "beide Hände" -> HandHold.BothHands, "über Kreuz rechts oben" -> HandHold.CrossHandsRightUp,
    "über Kreuz links oben" -> HandHold.CrossHandsLeftUp
  )

  /** Parses a stored value or a label (English, or a legacy German one); None for anything that is not one of the seven options. */
  def parse(raw: String): Option[HandHold] =
    Options.collectFirst { case (o, l) if value(o) == raw || l == raw => o }.orElse(LegacyLabels.get(raw))

  /** The dropdown can be used only while the Position dropdown shows Open. */
  def isAvailable(position: Option[Position]): Boolean = position.contains(Position.Open)

  /** The select's disabled state for the chosen position. */
  def isDisabled(position: Option[Position]): Boolean = !isAvailable(position)
