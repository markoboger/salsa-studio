package salsa.engine

import salsa.dsl.{CoordinationTravel, Koordination}

/** The "Richtung" dropdown of the top bar: whether the Koordination dances in place, forward (Adelante) or backward (Atrás).
  * The cases are the English-named salsa.dsl.CoordinationTravel values; the Spanish / German labels are shown in the UI.
  * The value is the English case name (as for the other dropdowns).
  */
object TravelChoice:

  /** The options in display order, with their labels. */
  val Options: Vector[(CoordinationTravel, String)] = Vector(
    CoordinationTravel.InPlace  -> "\u2014 in place \u2014",
    CoordinationTravel.Forward  -> "Adelante",
    CoordinationTravel.Backward -> "Atr\u00e1s"
  )

  /** The first option: today's Koordination in place. */
  val Default: CoordinationTravel = Options.head._1

  def label(t: CoordinationTravel): String = Options.collectFirst { case (o, l) if o == t => l }.getOrElse(t.toString)

  /** The stored value of a choice (its English case name). */
  def value(t: CoordinationTravel): String = t.toString

  /** Parses a stored value or a label; None for anything that is not one of the three options. */
  def parse(raw: String): Option[CoordinationTravel] =
    Options.collectFirst { case (o, l) if value(o) == raw || l == raw => o }
      .orElse(Option.when(raw == "— am Platz —")(CoordinationTravel.InPlace)) // legacy German label

  /** The dropdown can be used only while the Step dropdown shows Koordination. */
  def isAvailable(figureName: String): Boolean = Koordination.isKoordination(figureName)

  /** The select's disabled state for the chosen step. */
  def isDisabled(figureName: String): Boolean = !isAvailable(figureName)
