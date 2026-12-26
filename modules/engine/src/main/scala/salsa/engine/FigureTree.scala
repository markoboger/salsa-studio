package salsa.engine

import salsa.dsl.*

/** A figure option of the "Figur" dropdown: what the couple dances on top of the step in Open, under a hand hold. */
enum FigureVariant:
  /** "— keine —": the step as it is. */
  case NoFigure
  /** "Damenrechtsdrehung": the follower's full turn over her right shoulder on 5-6-7 (see LadyRightTurn). */
  case LadyRightTurn

/** One node of the figure decision tree: an option and the options that may follow it (sub-options, e.g. those of the
  * Adelante tree that depend on the figure chosen in the step before).
  */
final case class FigureNode(variant: FigureVariant, label: String, next: Vector[FigureNode] = Vector.empty)

/** The figure decision tree (KS-69, Marko 20:57), pure data:
  *
  *  Open
  *   └─ Handhaltung (every HandHoldChoice option)
  *        ├─ — keine —
  *        └─ Damenrechtsdrehung        (exists under every hand hold)
  *
  * byHold: the options under each hand hold (first = default). followUps: the sub-options that depend on the direction
  * (CoordinationTravel, e.g. Adelante) and the figure chosen in the step before; empty for now, the place where the
  * Adelante tree plugs in. Later figures are added as more nodes under the hand holds they exist for.
  */
final case class FigureTree(
    byHold: Map[HandHold, Vector[FigureNode]],
    followUps: Map[(CoordinationTravel, FigureVariant), Vector[FigureNode]] = Map.empty
):
  /** The options under a hand hold; a hold without an entry only has "— keine —". */
  def options(hold: HandHold): Vector[FigureNode] = byHold.getOrElse(hold, Vector(FigureTree.NoneNode))

  /** Does the hold offer this figure? */
  def offers(hold: HandHold, v: FigureVariant): Boolean = options(hold).exists(_.variant == v)

  /** The options after a figure in a direction (the Adelante sub-options); "— keine —" first. */
  def after(travel: CoordinationTravel, previous: FigureVariant): Vector[FigureNode] =
    FigureTree.NoneNode +: followUps.getOrElse((travel, previous), Vector.empty)

  /** The figure as danced: the chosen one if the hold offers it, else none. */
  def resolve(hold: HandHold, v: FigureVariant): FigureVariant = if offers(hold, v) then v else FigureVariant.NoFigure

object FigureTree:
  val NoneNode: FigureNode     = FigureNode(FigureVariant.NoFigure, "\u2014 none \u2014")
  val LadyRightTurnNode: FigureNode = FigureNode(FigureVariant.LadyRightTurn, "Right Turn")

  /** Stored values of the earlier name (KS-69 first version): restored as the Damenrechtsdrehung. */
  val LegacyValues: Map[String, FigureVariant] = Map("Damenrechtsdrehung" -> FigureVariant.LadyRightTurn, "\u2014 keine \u2014" -> FigureVariant.NoFigure, "LadyTurn" -> FigureVariant.LadyRightTurn, "Damendrehung" -> FigureVariant.LadyRightTurn)

  /** The tree as of KS-69: under every hand hold "— keine —" and "Damenrechtsdrehung". */
  val Default: FigureTree = FigureTree(HandHoldChoice.Options.map((h, _) => h -> Vector(NoneNode, LadyRightTurnNode)).toMap)

  /** The default figure option. */
  val DefaultVariant: FigureVariant = FigureVariant.NoFigure

  def label(v: FigureVariant): String = v match
    case FigureVariant.NoFigure => NoneNode.label
    case FigureVariant.LadyRightTurn => LadyRightTurnNode.label

  /** The stored / option value: the English case name. */
  def value(v: FigureVariant): String = v.toString

  def parse(s: String): Option[FigureVariant] = FigureVariant.values.find(v => value(v) == s || label(v) == s).orElse(LegacyValues.get(s))

  /** "Figur" is usable only while Position is Open (like Handhaltung); the value is kept while disabled. */
  def isAvailable(position: Option[Position]): Boolean = HandHoldChoice.isAvailable(position)
  def isDisabled(position: Option[Position]): Boolean  = !isAvailable(position)
