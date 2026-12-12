package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class HoldSpec extends AnyFunSuite with Matchers:
  import Hand.{Left as LeftHand, Right as RightHand}

  test("HandHold lists the named holds in the specified order") {
    HandHold.values.toList shouldBe List(
      HandHold.Left, HandHold.Right, HandHold.RightLeft, HandHold.RightRight, HandHold.LeftLeft,
      HandHold.BothHands, HandHold.CrossHandsRightUp, HandHold.CrossHandsLeftUp, HandHold.LeftRight)
  }

  test("every single-pair hold exposes the leader's hand first, then the follower's") {
    val expected = List(
      HandHold.Left       -> (LeftHand, LeftHand),
      HandHold.Right      -> (RightHand, RightHand),
      HandHold.RightLeft  -> (RightHand, LeftHand),
      HandHold.RightRight -> (RightHand, RightHand),
      HandHold.LeftLeft   -> (LeftHand, LeftHand),
      HandHold.LeftRight  -> (LeftHand, RightHand)
    )
    expected.foreach { case (h, (l, f)) =>
      (h.leader, h.follower) shouldBe (l, f)
      h.pairs shouldBe List((l, f))
      h.isCrossed shouldBe false
      h.top shouldBe None
    }
  }

  test("Left and Right have the same hand pairs as LeftLeft and RightRight (as specified)") {
    HandHold.Left.pairs shouldBe HandHold.LeftLeft.pairs
    HandHold.Right.pairs shouldBe HandHold.RightRight.pairs
    HandHold.Left should not be HandHold.LeftLeft
    HandHold.Left.covers(HandHold.LeftLeft) shouldBe true
  }

  test("BothHands and the crossed holds expose their pairs") {
    HandHold.BothHands.pairs shouldBe List((LeftHand, RightHand), (RightHand, LeftHand))
    HandHold.BothHands.isCrossed shouldBe false
    (HandHold.BothHands.leader, HandHold.BothHands.follower) shouldBe (LeftHand, RightHand)
    HandHold.CrossHandsRightUp.pairs shouldBe List((RightHand, LeftHand), (LeftHand, RightHand))
    HandHold.CrossHandsLeftUp.pairs shouldBe List((LeftHand, RightHand), (RightHand, LeftHand))
    (HandHold.CrossHandsRightUp.leader, HandHold.CrossHandsRightUp.follower) shouldBe (RightHand, LeftHand)
  }

  test("the crossed holds carry their own over/under information") {
    HandHold.CrossHandsRightUp.isCrossed shouldBe true
    HandHold.CrossHandsRightUp.top shouldBe Some(RightHand)
    HandHold.CrossHandsRightUp.order shouldBe Some(ArmOrder.RightOver)
    HandHold.CrossHandsLeftUp.top shouldBe Some(LeftHand)
    HandHold.CrossHandsLeftUp.order shouldBe Some(ArmOrder.LeftOver)
    ArmOrder.RightOver.top shouldBe RightHand
    ArmOrder.withTop(LeftHand) shouldBe ArmOrder.LeftOver
  }

  test("a hold lists every hand it uses") {
    HandHold.LeftRight.hands shouldBe List(L.left, F.right)
    HandHold.BothHands.hands.toSet shouldBe Set(L.left, L.right, F.left, F.right)
  }

  test("HandHold(leader, follower) picks the matching single-pair hold") {
    HandHold(LeftHand, RightHand) shouldBe HandHold.LeftRight
    HandHold(RightHand, LeftHand) shouldBe HandHold.RightLeft
    HandHold(LeftHand, LeftHand) shouldBe HandHold.LeftLeft
    HandHold(RightHand, RightHand) shouldBe HandHold.RightRight
    HandHold.LeftRight match
      case HandHold(l, f) => (l, f) shouldBe (LeftHand, RightHand)
      case _              => fail("no match")
    (HandHold.unapply(HandHold.BothHands)) shouldBe None
  }

  test("the DSL maps hand-to-hand syntax to the named holds, whichever dancer is written first") {
    (L.left holds F.right) shouldBe HandHold.LeftRight
    (L.right holds F.left) shouldBe HandHold.RightLeft
    (L.left holds F.left) shouldBe HandHold.LeftLeft
    (L.right holds F.right) shouldBe HandHold.RightRight
    (F.right holds L.left) shouldBe HandHold.LeftRight
    (F.left holds L.right) shouldBe HandHold.RightLeft
    (F.right on L.right) shouldBe HandHold.RightRight
  }

  test("a hand-to-hand hold needs one hand of each dancer") {
    an[IllegalArgumentException] should be thrownBy (L.left holds L.right)
  }

  test("hands can touch body points: back, shoulder, waist and behind the head") {
    val c = L.right on F.back
    c.hand shouldBe HandRef(Dancer.Leader, RightHand)
    c.target shouldBe BodyRef(Dancer.Follower, BodyPart.Back)
    c.isSelfContact shouldBe false
    (F.left on L.shoulder(RightHand)) shouldBe (F.left on L.rightShoulder)
    (F.left on L.rightShoulder).target.part shouldBe BodyPart.Shoulder(RightHand)
    (L.left on F.leftWaist).target.part shouldBe BodyPart.Waist(LeftHand)
    (L.right on F.waist(RightHand)).target.part shouldBe BodyPart.Waist(RightHand)
    (F.right on L.behindHead).target.part shouldBe BodyPart.BehindHead
    (L.right on L.leftShoulder).isSelfContact shouldBe true
  }

  test("contacts read well in messages") {
    (L.right on F.back).toString shouldBe "L.right on F.back"
    (F.left on L.rightShoulder).toString shouldBe "F.left on L.rightShoulder"
  }

  test("Holds.of sorts holds, contacts and an order into their slots") {
    val h = Holds.of(HandHold.LeftRight, L.right on F.back, ArmOrder.RightOver)
    h shouldBe Holds(Set(HandHold.LeftRight), Set(L.right on F.back), Some(ArmOrder.RightOver))
    Holds.of() shouldBe Holds.Empty
  }

  test("facing each other same-side pairs cross; facing the same way opposite-side pairs cross") {
    val rrll = Holds(Set(HandHold.RightRight, HandHold.LeftLeft))
    rrll.crossings(FollowerRule.Mirror) shouldBe List((HandHold.RightRight, HandHold.LeftLeft))
    rrll.crossings(FollowerRule.Parallel) shouldBe Nil
    val both = Holds(Set(HandHold.BothHands))
    both.crossings(FollowerRule.Mirror) shouldBe Nil
    both.crossings(FollowerRule.Parallel) shouldBe List((HandHold.BothHands, HandHold.BothHands))
    Holds(Set(HandHold.LeftRight, HandHold.RightLeft)).crossings(FollowerRule.Mirror) shouldBe Nil
  }

  test("a single hold and contacts never cross") {
    Holds(Set(HandHold.LeftRight)).crossings(FollowerRule.Parallel) shouldBe Nil
    Holds(Set(HandHold.LeftRight), Set(L.right on F.back)).crossings(FollowerRule.Mirror) shouldBe Nil
  }

  test("layer: the leader's top hand is over, the other under; uncrossed arms have no layer") {
    val crossed = Holds(Set(HandHold.RightRight, HandHold.LeftLeft), Set.empty, Some(ArmOrder.RightOver))
    crossed.layer(RightHand, FollowerRule.Mirror) shouldBe Some(Layer.Over)
    crossed.layer(LeftHand, FollowerRule.Mirror) shouldBe Some(Layer.Under)
    crossed.layer(RightHand, FollowerRule.Parallel) shouldBe None // not crossed when facing the same way
    val declared = Holds(Set(HandHold.CrossHandsLeftUp))
    declared.layer(LeftHand, FollowerRule.Mirror) shouldBe Some(Layer.Over)
    declared.layer(RightHand, FollowerRule.Mirror) shouldBe Some(Layer.Under)
    Holds(Set(HandHold.LeftRight)).layer(LeftHand, FollowerRule.Mirror) shouldBe None
    Layer.Over.opposite shouldBe Layer.Under
  }
