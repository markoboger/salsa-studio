package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.{Dancer, HandHold, Position}

class BarHoldLabelsSpec extends AnyFunSuite with Matchers:
  private val fig = CaptureTake.BasicStep.label
  private def board(dancer: Dancer = Dancer.Leader): LeaderboardTable =
    LeaderboardTable.fromCaptured(fig, 32, Vector.empty, Vector.empty, dancer = dancer)

  test("the captured Library of Dance BasicStep board starts in Closed position") {
    board().barStartPosition(1) shouldBe Some(Position.Closed)
  }

  test("Apply Hold of Half Open relabels the bar header of Leaderboard and Followerboard, keeping the handhold") {
    val labels = BarHoldLabels.Empty.set(fig, 1, HoldKey.of(Position.HalfOpen, None), beat = 0.0)
    for dancer <- Seq(Dancer.Leader, Dancer.Follower) do
      val before = board(dancer)
      val after  = labels.applyTo(before)
      after.barStartPosition(1) shouldBe Some(Position.HalfOpen)
      after.barStartHandHold(1) shouldBe before.barStartHandHold(1)
      after.barStartStateLabel(1) shouldBe ("HalfOpen" + before.barStartHandHold(1).map(h => ", " + HandHoldChoice.label(h)).getOrElse(""))
      after.barHeaderLabel(1) shouldBe after.moveOf(1) + " \u00b7 " + after.barStartStateLabel(1)
      // other bars stay as they were
      before.bars.filter(_ != 1).foreach(b => after.barStartStateLabel(b) shouldBe before.barStartStateLabel(b))
  }

  test("Apply Hold of Open also sets the bar's Handhold; Open without handhold clears it") {
    val lr = BarHoldLabels.Empty.set(fig, 2, HoldKey.of(Position.Open, Some(HandHold.RightLeft)), beat = 8.0).applyTo(board())
    lr.barStartStateLabel(2) shouldBe "Open, " + HandHoldChoice.label(HandHold.RightLeft)
    val none = BarHoldLabels.Empty.set(fig, 2, HoldKey.of(Position.Open, None), beat = 8.0).applyTo(board())
    none.barStartPosition(2) shouldBe Some(Position.Open)
    none.barStartHandHold(2) shouldBe None
    none.barStartStateLabel(2) shouldBe "Open"
  }

  test("labels of another figure do not touch this board") {
    val other = BarHoldLabels.Empty.set("Crossbody Lead", 1, HoldKey.of(Position.HalfOpen, None), 0.0)
    other.applyTo(board()) shouldBe board()
  }

  test("Learn Hold relabels the bar only when the chosen hold differs from the shown header") {
    val half = HoldKey.of(Position.HalfOpen, None)
    BarHoldLabels.differs(half, Some(Position.Closed), Some(HandHold.LeftRight)) shouldBe true
    BarHoldLabels.differs(HoldKey.of(Position.Closed, None), Some(Position.Closed), Some(HandHold.LeftRight)) shouldBe false
    BarHoldLabels.differs(HoldKey.of(Position.Open, Some(HandHold.RightLeft)), Some(Position.Open), Some(HandHold.LeftRight)) shouldBe true
    BarHoldLabels.differs(HoldKey.of(Position.Open, Some(HandHold.LeftRight)), Some(Position.Open), Some(HandHold.LeftRight)) shouldBe false
    val same = BarHoldLabels.Empty.learn(fig, 1, HoldKey.of(Position.Closed, None), 0.0, Some(Position.Closed), Some(HandHold.LeftRight))
    same shouldBe BarHoldLabels.Empty
    val changed = BarHoldLabels.Empty.learn(fig, 1, half, 0.0, Some(Position.Closed), Some(HandHold.LeftRight))
    changed.applyTo(board()).barStartPosition(1) shouldBe Some(Position.HalfOpen)
  }

  test("JSON round-trip keeps positions, Open handholds and beats") {
    val labels = BarHoldLabels.Empty
      .set(fig, 1, HoldKey.of(Position.HalfOpen, Some(HandHold.LeftRight)), 3.0)
      .set(fig, 2, HoldKey.of(Position.Open, Some(HandHold.CrossHandsRightUp)), 8.0)
      .set(fig, 3, HoldKey.of(Position.Open, None), 16.0)
      .set("Crossbody Lead", 1, HoldKey.of(Position.Cuddle, None), 0.0)
    val json = BarHoldLabelCodec.encode(labels)
    BarHoldLabelCodec.decode(json) shouldBe Right(labels)
    BarHoldLabelCodec.decode("garbage").isLeft shouldBe true
    labels.get(fig, 1).map(_.handHold) shouldBe Some(None) // HalfOpen is keyed by position only
  }

  test("Reset Count drops only the label assigned at that count; Reset Figure drops the figure's labels") {
    val labels = BarHoldLabels.Empty
      .set(fig, 1, HoldKey.of(Position.HalfOpen, None), 2.0)
      .set(fig, 2, HoldKey.of(Position.Open, Some(HandHold.LeftRight)), 9.0)
      .set("Crossbody Lead", 1, HoldKey.of(Position.Cuddle, None), 2.0)
    val afterCount = labels.resetBeat(fig, 2.0)
    afterCount.get(fig, 1) shouldBe None
    afterCount.get(fig, 2).map(_.position) shouldBe Some(Position.Open)
    afterCount.get("Crossbody Lead", 1).map(_.position) shouldBe Some(Position.Cuddle)
    labels.resetBeat(fig, 5.0) shouldBe labels
    val afterFigure = labels.resetFigure(fig)
    afterFigure.barsOf(fig) shouldBe empty
    afterFigure.applyTo(board()) shouldBe board()
    afterFigure.get("Crossbody Lead", 1).map(_.position) shouldBe Some(Position.Cuddle)
  }
