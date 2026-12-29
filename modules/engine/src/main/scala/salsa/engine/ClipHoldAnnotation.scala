package salsa.engine

import salsa.dsl.{HandHold, Position}

/** Per-clip handhold corrections that replace a wrong catalog / ML annotation.
  *
  * Spot Turn keeps its own correction. "Sweetheart, Windows, Mixmaster Combo"
  * (yt:library_of_dance_more:wim) starts in Right-Right, but the catalog default annotates Left-Right
  * for every phrase. The opening Right-Right runs through phrase 3 count 3 (absolute index 19);
  * from phrase 3 count 4 the existing Left-Right annotation is kept.
  *
  * "Crossed-Hand Matador" and "Sombrero Neck Roll" are Cross Hands (Right Up) throughout.
  * "Chained Spot Turns, Arch Turn Free Spin" follows Marko's phrase sequence, including a Free Spin
  * with no handhold from phrase 5 count 5 through phrase 5 count 8.
  */
object ClipHoldAnnotation:
  val WimClipId: String = "yt:library_of_dance_more:wim"
  val MatadorClipId: String = "yt:library_of_dance_more:chm"
  val SombreroClipId: String = "yt:library_of_dance_more:snr"
  val ChainSpotClipId: String = "yt:library_of_dance_more:csa"

  /** Last absolute count (phrase 1 count 1 = 1) of the opening Right-Right on the Sweetheart combo. */
  val WimRightRightThroughIndex: Int = 19

  private def matches(figureName: String, id: String): Boolean =
    figureName != null && (figureName == id || figureName.startsWith(id + " · "))

  def isWim(figureName: String): Boolean = matches(figureName, WimClipId)
  def isMatador(figureName: String): Boolean = matches(figureName, MatadorClipId)
  def isSombrero(figureName: String): Boolean = matches(figureName, SombreroClipId)
  def isChainSpot(figureName: String): Boolean = matches(figureName, ChainSpotClipId)
  def isCrossedRightUp(figureName: String): Boolean = isMatador(figureName) || isSombrero(figureName)

  def applies(figureName: String): Boolean =
    SpotTurnHoldAnnotation.applies(figureName) || isWim(figureName) || isCrossedRightUp(figureName) || isChainSpot(figureName)

  def wimHoldAt(bar: Int, count: Int, existing: Option[HandHold]): Option[HandHold] =
    val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
    if idx <= WimRightRightThroughIndex then Some(HandHold.RightRight)
    else existing.orElse(Some(HandHold.LeftRight))

  /** Phrase 1 count 1 = index 1.
    * Both Hands through phrase 2 count 4 (index 12).
    * Left-Right from phrase 2 count 5 (13) through phrase 3 count 4 (20).
    * Right-Left from phrase 3 count 5 (21) through phrase 3 count 8 (24).
    * Left-Right from phrase 4 count 1 (25) through phrase 4 count 4 (28).
    * Right-Left from phrase 4 count 5 (29) through phrase 5 count 4 (36).
    * Free Spin, no handhold, phrase 5 count 5 (37) through phrase 5 count 8 (40).
    * Both Hands from phrase 6 count 1 (41) to the end.
    */
  def chainHoldAt(bar: Int, count: Int): Option[HandHold] =
    val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
    if idx <= 12 then Some(HandHold.BothHands)
    else if idx <= 20 then Some(HandHold.LeftRight)
    else if idx <= 24 then Some(HandHold.RightLeft)
    else if idx <= 28 then Some(HandHold.LeftRight)
    else if idx <= 36 then Some(HandHold.RightLeft)
    else if idx <= 40 then None
    else Some(HandHold.BothHands)

  def isFreeSpin(figureName: String, bar: Int, count: Int): Boolean =
    if !isChainSpot(figureName) then false
    else
      val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
      idx >= 37 && idx <= 40

  /** Crossed-hand magnets are the same-side pairs Right-Right and Left-Left.
    * HoldAttractors.pairsFor still maps CrossHandsRightUp to Left-Right + Right-Left for other clips.
    */
  def pairsFor(figureName: String, position: Option[Position], handHold: Option[HandHold]): Set[MagnetPair] =
    if isCrossedRightUp(figureName) && handHold.contains(HandHold.CrossHandsRightUp) then
      Set(MagnetPair.RightRight, MagnetPair.LeftLeft)
    else HoldAttractors.pairsFor(position, handHold)

  private def rewrite(t: LeaderboardTable, holdAt: (Int, Int, Option[HandHold]) => Option[HandHold]): LeaderboardTable =
    val rewritten = t.rows.map(r => r.copy(handHold = holdAt(r.bar, r.count, r.handHold)))
    val marked = LeaderboardTable.markHandHoldChanges(rewritten)
    val positions =
      if t.barStartPositions.values.exists(_.isDefined) then t.barStartPositions
      else t.bars.map(b => b -> Some(Position.Open)).toMap
    t.copy(
      rows = marked,
      barStartHandHolds = LeaderboardTable.barStartHandHoldsOf(marked),
      barStartPositions = positions
    )

  def applyTo(t: LeaderboardTable): LeaderboardTable =
    if SpotTurnHoldAnnotation.applies(t.figureName) then SpotTurnHoldAnnotation.applyTo(t)
    else if t.rows.isEmpty then t
    else if isWim(t.figureName) then rewrite(t, (bar, count, existing) => wimHoldAt(bar, count, existing))
    else if isCrossedRightUp(t.figureName) then rewrite(t, (_, _, _) => Some(HandHold.CrossHandsRightUp))
    else if isChainSpot(t.figureName) then rewrite(t, (bar, count, _) => chainHoldAt(bar, count))
    else t
