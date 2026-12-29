package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, HandHold, Position}

class SpotTurnHoldAnnotationSpec extends AnyFunSuite with Matchers:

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

  private def predictedSpotTurn: LeaderboardTable =
    val rows = (for bar <- 1 to 3; count <- 1 to 8 yield
      val hold =
        if bar == 1 && count < 3 then None
        else if bar == 3 && count == 8 then Some(HandHold.RightRight)
        else if (bar == 2 && count >= 5) || bar == 3 then Some(HandHold.RightLeft)
        else Some(HandHold.RightRight)
      row(bar, count, hold)
    ).toVector
    val marked = LeaderboardTable.markHandHoldChanges(rows)
    LeaderboardTable(
      figureName = "Spot Turn",
      rows = marked,
      barStartHandHolds = LeaderboardTable.barStartHandHoldsOf(marked),
      barStartPositions = (1 to 3).map(b => b -> Some(Position.Open)).toMap
    )

  test("Spot Turn annotation is Left-Right throughout, Both Hands only during the temporary Right-Left, never Right-Right"):
    val fixed = SpotTurnHoldAnnotation.applyTo(predictedSpotTurn)
    val holds = (for bar <- 1 to 3; count <- 1 to 8 yield
      HoldAttractors.detectHoldAt(fixed, bar, count)
    ).toVector
    holds.foreach { case (pos, hh) =>
      pos shouldBe Some(Position.Open)
      hh should not be Some(HandHold.RightRight)
      hh should not be Some(HandHold.RightLeft)
    }
    for bar <- 1 to 3; count <- 1 to 8 do
      val idx = SpotTurnHoldAnnotation.absoluteIndex(bar, count)
      val hh = HoldAttractors.detectHoldAt(fixed, bar, count)._2
      val pairs = HoldAttractors.pairsFor(Some(Position.Open), hh)
      pairs should contain (MagnetPair.LeftRight)
      pairs should not contain MagnetPair.RightRight
      if idx >= SpotTurnHoldAnnotation.RightLeftFromIndex && idx <= SpotTurnHoldAnnotation.RightLeftToIndex then
        hh shouldBe Some(HandHold.BothHands)
        pairs should contain (MagnetPair.RightLeft)
      else
        hh shouldBe Some(HandHold.LeftRight)
        pairs should not contain MagnetPair.RightLeft

  test("other figures keep their predicted handholds"):
    val other = predictedSpotTurn.copy(figureName = "Behind-the-Back Hand Change, Spot Turn")
    SpotTurnHoldAnnotation.applyTo(other) shouldBe other

  test("annotated Left-Right pain prefers a lateral correction that lines the partners up"):
    // Follower is shifted sideways by +0.28 m in x relative to a facing Left-Right hold.
    val samples = (0 until 16).toVector.map { i =>
      val lPalm = Vec3(-0.05, 1.05, 0.18)
      val fPalm = Vec3(0.23, 1.05, 0.22)
      PainSample(
        timeSec = i * 0.25,
        sites = Map(
          AttractorSite.LeaderLeftPalm -> lPalm,
          AttractorSite.FollowerRightPalm -> fPalm
        ),
        activePairs = Set(MagnetPair.LeftRight),
        leaderTorso = Vec3(0.0, 0.9, 0.0),
        followerTorso = Vec3(0.28, 0.9, 0.55),
        position = Some(Position.Open)
      )
    }
    val res = CouplePainOptimizer.optimize(samples)
    res.beforeAvgPainM should be > 0.25
    res.afterAvgPainM should be < res.beforeAvgPainM - 0.15
    res.offset.dx shouldBe (-0.28 +- 0.06)
