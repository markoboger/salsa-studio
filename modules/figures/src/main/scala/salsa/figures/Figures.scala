package salsa.figures

import salsa.dsl.*
import salsa.dsl.Position.*

/** Marko's figures. Edit this file while sbt ~web/fastLinkJS and vite dev are running;
  * the browser reloads with the new figure on save.
  */
object Figures:

  /** Leader: left forward on 1, replace on 2, close on 3, pause on 4. */
  val frontBasic: Figure = figure("front basic", Closed)(LF.forward, RF.replace, LF.close, pause)

  /** Leader: right back on 5, replace on 6, close on 7, pause on 8. */
  val backBasic: Figure = figure("back basic", Closed)(RF.back, LF.replace, RF.close, pause)

  /** The basic step (forward/back basic) in closed position. The follower is mirrored automatically. */
  val basic: Figure = (frontBasic andThen backBasic).named("basic")

  /** The same basic in open facing position with a two-hand hold. */
  val basicOpen: Figure = basic.in(OpenFacing).named("basic (open)")

  /** Figures offered in the UI; the first one is played by default. */
  val all: List[Figure] = List(basic, basicOpen)
