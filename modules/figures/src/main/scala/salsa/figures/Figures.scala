package salsa.figures

import salsa.dsl.*
import salsa.dsl.Position.*

/** Marko's figures. Edit this file while sbt ~web/fastLinkJS and vite dev are running;
  * the browser reloads with the new figure on save.
  */
object Figures:

  /** The basic step; the cell offsets are in salsa.dsl.BasicStep. The follower is mirrored
    * automatically. Play dances it from the displayed static pose (Figure.startingFrom), so its Closed position
    * here is only the default when no pose is shown.
    */
  val basicStep: Figure = BasicStep.figure(Closed)

  /** Koordination: the basic step's weight shifts and hip swing danced in place (no foot moves); see salsa.dsl.Koordination. */
  val koordination: Figure = Koordination.figure(Closed)

  /** Cucaracha (first draft): a side step of one cell to each side, back home in between; see salsa.dsl.Cucaracha. */
  val cucaracha: Figure = Cucaracha.figure(Closed)

  /** Guapea: the basic step with the leader's L back on 1 and a small sideways R on 5; the follower keeps her BasicStep; see salsa.dsl.Guapea. */
  val guapea: Figure = Guapea.figure(Closed)

  /** The basic step in closed position. */
  val basic: Figure = basicStep

  /** The name the basic step had before it was renamed to "BasicStep"; still accepted when restoring a saved selection. */
  val FormerBasicStepName: String = "Grundschritt"

  /** The figure with this name, also accepting the former German name of the basic step (old saved state). */
  def byName(name: String): Option[Figure] =
    all.find(_.name == name).orElse(if name == FormerBasicStepName then Some(basicStep) else None)

  /** Figures offered in the UI; the first one is played by default. */
  val all: List[Figure] = List(basicStep, koordination, cucaracha, guapea)
