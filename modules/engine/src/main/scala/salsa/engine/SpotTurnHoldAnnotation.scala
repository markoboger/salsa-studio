package salsa.engine

import salsa.dsl.{HandHold, Position}

/** Corrected handhold annotation of the Library of Dance take "Spot Turn".
  *
  * The step-classifier predictions label Right-Right from phrase 1 count 3, Right-Left from phrase 2 count 5,
  * and Right-Right again at phrase 3 count 8. Marko observed that this figure holds Left-Right throughout,
  * never Right-Right, and only temporarily adds Right-Left (Both Hands) where that change was already annotated.
  */
object SpotTurnHoldAnnotation:
  val FigureName: String = "Spot Turn"

  /** Phrase 2 count 5, absolute count index 13 (phrase 1 count 1 = 1). */
  val RightLeftFromIndex: Int = 13
  /** Phrase 3 count 7, absolute count index 23. Phrase 3 count 8 returns to Left-Right only. */
  val RightLeftToIndex: Int = 23

  def applies(figureName: String): Boolean =
    figureName == FigureName

  def absoluteIndex(bar: Int, count: Int): Int =
    (math.max(1, bar) - 1) * 8 + math.max(1, count)

  def holdAt(bar: Int, count: Int): HandHold =
    val idx = absoluteIndex(bar, count)
    if idx >= RightLeftFromIndex && idx <= RightLeftToIndex then HandHold.BothHands
    else HandHold.LeftRight

  def applyTo(t: LeaderboardTable): LeaderboardTable =
    if !applies(t.figureName) || t.rows.isEmpty then t
    else
      val rewritten = t.rows.map(r => r.copy(handHold = Some(holdAt(r.bar, r.count))))
      val marked = LeaderboardTable.markHandHoldChanges(rewritten)
      val positions =
        if t.barStartPositions.values.exists(_.isDefined) then t.barStartPositions
        else t.bars.map(b => b -> Some(Position.Open)).toMap
      t.copy(
        rows = marked,
        barStartHandHolds = LeaderboardTable.barStartHandHoldsOf(marked),
        barStartPositions = positions
      )
