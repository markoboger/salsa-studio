package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.dsl.ValidationError.*

class HoldValidationSpec extends AnyFunSuite with Matchers:
  private val slots = Seq(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)

  test("using one hand twice is rejected") {
    val bad  = figure("twice", Position.Closed, HandHold.LeftRight, L.left on F.back)(slots*)
    val errs = Validation.validate(bad)
    errs should contain(HandUsedTwice("twice", 0, L.left))
    errs.map(_.message) should contain(
      "Figure 'twice', bar 1, count 1: the hand L.left is used by more than one hold; a hand can only hold one thing.")
  }

  test("a hand held by a hand hold cannot also touch a body point") {
    val bad = figure("twice2", Position.Closed, HandHold.LeftRight, F.right on L.rightShoulder)(slots*)
    Validation.validate(bad) should contain(HandUsedTwice("twice2", 0, F.right))
  }

  test("two hand holds that share a hand are rejected") {
    val bad = figure("overlap", Position.Open, HandHold.BothHands, HandHold.RightLeft)(slots*)
    Validation.validate(bad).collect { case e: HandUsedTwice => e.hand }.toSet shouldBe Set(L.right, F.left)
  }

  test("a contact on the dancer's own body is rejected") {
    val self = L.right on L.leftShoulder
    val bad  = figure("self", Position.Closed, HandHold.LeftRight, self)(slots*)
    val errs = Validation.validate(bad)
    errs should contain(SelfContact("self", 0, self))
    errs.map(_.message) should contain(
      "Figure 'self', bar 1, count 1: the contact L.right on L.leftShoulder touches the dancer's own body; " +
        "a hand must hold the partner.")
  }

  test("a follower contact on herself is rejected too") {
    val self = F.left on F.back
    Validation.validate(figure("self2", Position.Closed, HandHold.LeftRight, self)(slots*)) should contain(
      SelfContact("self2", 0, self))
  }

  test("crossed arms without an over/under order are rejected") {
    val bad  = figure("cross", Position.Open, HandHold.RightRight, HandHold.LeftLeft)(slots*)
    val errs = Validation.validate(bad)
    errs shouldBe List(CrossingWithoutOrder("cross", 0, HandHold.RightRight, HandHold.LeftLeft))
    errs.head.message shouldBe
      "Figure 'cross', bar 1, count 1: the holds RightRight and LeftLeft cross but have no over/under order " +
        "(add ArmOrder.RightOver or ArmOrder.LeftOver)."
  }

  test("crossed arms with an order are accepted and compile") {
    val ok = figure("ok", Position.Open, HandHold.RightRight, HandHold.LeftLeft, ArmOrder.LeftOver)(slots*)
    Validation.validate(ok) shouldBe Nil
    Timeline.compile(ok).isRight shouldBe true
  }

  test("a crossed hold carries its own order") {
    Validation.validate(figure("cc", Position.Open, HandHold.CrossHandsRightUp)(slots*)) shouldBe Nil
    Validation.validate(figure("cc2", Position.Open, HandHold.CrossHandsLeftUp)(slots*)) shouldBe Nil
  }

  test("an explicit order that contradicts a crossed hold is rejected") {
    val bad = figure("clash", Position.Open, HandHold.CrossHandsRightUp, ArmOrder.LeftOver)(slots*)
    Validation.validate(bad) shouldBe List(ConflictingCrossingOrder("clash", 0, HandHold.CrossHandsRightUp, ArmOrder.LeftOver))
    Validation.validate(figure("fine", Position.Open, HandHold.CrossHandsRightUp, ArmOrder.RightOver)(slots*)) shouldBe Nil
  }

  test("facing each other BothHands is uncrossed, facing the same way it needs an order") {
    Validation.validate(figure("open both", Position.Open, HandHold.BothHands)(slots*)) shouldBe Nil
    val bad = figure("shadow both", Position.ShadowFollower, HandHold.BothHands)(slots*)
    Validation.validate(bad) shouldBe List(CrossingWithoutOrder("shadow both", 0, HandHold.BothHands, HandHold.BothHands))
    Validation.validate(figure("cuddle", Position.Cuddle)(slots*)) shouldBe Nil
  }

  test("Closed no longer requires a hand hold: the symmetric embrace is made of shoulder contacts") {
    Position.Closed.requiredHolds shouldBe Set.empty
    Validation.validate(figure("loose", Position.Closed, HandHold.RightLeft)(slots*)) shouldBe Nil
    Validation.validate(figure("embrace", Position.Closed)(slots*)) shouldBe Nil
  }

  test("a hold that covers the required one satisfies it") {
    Validation.validate(figure("both", Position.Closed, HandHold.BothHands)(slots*)) shouldBe Nil
  }

  test("Closed with only a hand hold is valid; the contacts are optional") {
    Validation.validate(figure("hand only", Position.Closed, HandHold.LeftRight)(slots*)) shouldBe Nil
  }
