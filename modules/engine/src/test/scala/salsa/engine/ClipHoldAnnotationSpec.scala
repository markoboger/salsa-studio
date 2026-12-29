package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{HandHold, Position}

class ClipHoldAnnotationSpec extends AnyFunSuite with Matchers:

  private def row(bar: Int, count: Int, hold: Option[HandHold]): LeaderboardRow =
    LeaderboardRow(
      bar = bar,
      count = count,
      beat = (bar - 1) * 8 + count,
      stepNumber = None,
      category = "",
      foot = None,
      expectedFoot = None,
      exception = false,
      ruleStatus = LeaderboardRuleStatus.Valid,
      note = "",
      edited = false,
      handHold = hold
    )

  private def table(figure: String, bars: Int): LeaderboardTable =
    val rows = (for bar <- 1 to bars; count <- 1 to 8 yield
      row(bar, count, if bar == 1 && count == 1 then Some(HandHold.LeftRight) else None)
    ).toVector
    val marked = LeaderboardTable.markHandHoldChanges(rows)
    LeaderboardTable(
      figureName = figure,
      rows = marked,
      barStartHandHolds = LeaderboardTable.barStartHandHoldsOf(marked),
      barStartPositions = (1 to bars).map(b => b -> Some(Position.Open)).toMap
    )

  private def wimTable: LeaderboardTable =
    table("yt:library_of_dance_more:wim · Library of Dance · Sweetheart, Windows, Mixmaster Combo", 6)

  test("Sweetheart Windows Mixmaster Combo starts with Right-Right through phrase 3 count 3 and keeps later Left-Right"):
    val fixed = ClipHoldAnnotation.applyTo(wimTable)
    for bar <- 1 to 6; count <- 1 to 8 do
      val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
      val (pos, hh) = HoldAttractors.detectHoldAt(fixed, bar, count)
      pos shouldBe Some(Position.Open)
      val pairs = HoldAttractors.pairsFor(pos, hh)
      if idx <= ClipHoldAnnotation.WimRightRightThroughIndex then
        hh shouldBe Some(HandHold.RightRight)
        pairs shouldBe Set(MagnetPair.RightRight)
        pairs should not contain MagnetPair.LeftRight
      else
        hh shouldBe Some(HandHold.LeftRight)
        pairs shouldBe Set(MagnetPair.LeftRight)

  test("ClipHoldAnnotation leaves unrelated clips unchanged and still corrects Spot Turn"):
    val other = wimTable.copy(figureName = "BasicStep")
    ClipHoldAnnotation.applyTo(other) shouldBe other
    ClipHoldAnnotation.applies("Spot Turn") shouldBe true
    ClipHoldAnnotation.isWim("yt:library_of_dance_more:wim") shouldBe true
    ClipHoldAnnotation.isWim("yt:library_of_dance_more:win") shouldBe false
    ClipHoldAnnotation.isChainSpot("yt:library_of_dance_more:cst") shouldBe false

  test("Crossed-Hand Matador and Sombrero Neck Roll are Cross Hands Right Up with same-side magnets"):
    for figure <- Seq(
      "yt:library_of_dance_more:chm · Library of Dance · Crossed-Hand Matador",
      "yt:library_of_dance_more:snr · Library of Dance · Sombrero Neck Roll"
    ) do
      val fixed = ClipHoldAnnotation.applyTo(table(figure, 6))
      for bar <- 1 to 6; count <- 1 to 8 do
        val (pos, hh) = HoldAttractors.detectHoldAt(fixed, bar, count)
        pos shouldBe Some(Position.Open)
        hh shouldBe Some(HandHold.CrossHandsRightUp)
        HandHoldChoice.label(hh.get) shouldBe "Cross Hands (Right Up)"
        val pairs = ClipHoldAnnotation.pairsFor(figure, pos, hh)
        pairs shouldBe Set(MagnetPair.RightRight, MagnetPair.LeftLeft)
        pairs should not contain MagnetPair.LeftRight
        pairs should not contain MagnetPair.RightLeft
      end for
    ClipHoldAnnotation.isCrossedRightUp("yt:library_of_dance_more:chc") shouldBe false
    ClipHoldAnnotation.isCrossedRightUp("yt:library_of_dance_more:nrd") shouldBe false

  test("Chained Spot Turns follow Both Hands, Left-Right, Right-Left and Free Spin"):
    val figure = "yt:library_of_dance_more:csa · Library of Dance · Chained Spot Turns, Arch Turn Free Spin"
    val fixed = ClipHoldAnnotation.applyTo(table(figure, 6))
    for bar <- 1 to 6; count <- 1 to 8 do
      val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
      val (pos, hh) = HoldAttractors.detectHoldAt(fixed, bar, count)
      val expected =
        if idx <= 12 then Some(HandHold.BothHands)
        else if idx <= 20 then Some(HandHold.LeftRight)
        else if idx <= 24 then Some(HandHold.RightLeft)
        else if idx <= 28 then Some(HandHold.LeftRight)
        else if idx <= 36 then Some(HandHold.RightLeft)
        else if idx <= 40 then None
        else Some(HandHold.BothHands)
      hh shouldBe expected
      val pairs = ClipHoldAnnotation.pairsFor(figure, pos.orElse(Some(Position.Open)), hh)
      expected match
        case Some(HandHold.BothHands) => pairs shouldBe Set(MagnetPair.LeftRight, MagnetPair.RightLeft)
        case Some(HandHold.LeftRight) => pairs shouldBe Set(MagnetPair.LeftRight)
        case Some(HandHold.RightLeft) => pairs shouldBe Set(MagnetPair.RightLeft)
        case None => pairs shouldBe empty
        case other => fail(s"unexpected hold $other")
    end for
