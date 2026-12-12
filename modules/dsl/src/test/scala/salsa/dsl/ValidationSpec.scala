package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class ValidationSpec extends AnyFunSuite with Matchers:
  test("a figure that does not fill whole 8-counts is rejected with a clear message") {
    val half = figure("half", Position.Closed)(LF.forward, RF.replace, LF.close, pause)
    val Left(errs) = Timeline.compile(half): @unchecked
    errs shouldBe List(ValidationError.IncompleteEightCount("half", 4))
    errs.head.message shouldBe "Figure 'half' spans 4 counts; a figure must fill whole 8-counts (add 4 counts or pauses)."
  }

  test("stepping twice with the same foot is rejected and names the count") {
    val bad = figure("stomp", Position.Closed)(LF.forward, LF.close, RF.inPlace, pause, RF.back, LF.replace, RF.close, pause)
    val Left(errs) = Timeline.compile(bad): @unchecked
    errs.map(_.message) should contain(
      "Figure 'stomp', bar 1, count 2: the leader steps Left.Close but the weight is already on the Left foot. " +
        "Alternate the feet or use the other foot."
    )
  }

  test("closed position does not require a hand-to-hand hold: the embrace is made of shoulder contacts") {
    val noHold = figure("loose", Position.Closed, L.right holds F.left)(
      LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
    Validation.validate(noHold) shouldBe Nil
    Position.Closed.requiredHolds shouldBe Set.empty
  }

  test("an empty figure is rejected") {
    Validation.validate(Figure("nothing", Vector.empty)).map(_.message) shouldBe List("Figure 'nothing' has no counts.")
  }

  test("a valid basic has no errors") {
    val basic = figure("basic", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause)
    Validation.validate(basic) shouldBe Nil
  }
