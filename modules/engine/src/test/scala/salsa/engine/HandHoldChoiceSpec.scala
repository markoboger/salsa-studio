package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.{HandHold, Position}

class HandHoldChoiceSpec extends AnyFunSuite:

  private val labels = Vector(
    "Left–Right", "Right–Left", "Right–Right", "Left–Left",
    "Both Hands", "Cross Hands (Right Up)", "Cross Hands (Left Up)"
  )

  test("the Handhaltung options have the specified English labels in the specified order") {
    assert(HandHoldChoice.Options.map(_._2) == labels)
  }

  test("the Handhaltung options are the English-named holds in the specified order") {
    assert(HandHoldChoice.Options.map(_._1) == Vector(
      HandHold.LeftRight, HandHold.RightLeft, HandHold.RightRight, HandHold.LeftLeft,
      HandHold.BothHands, HandHold.CrossHandsRightUp, HandHold.CrossHandsLeftUp
    ))
    assert(HandHoldChoice.Options.map(_._1).distinct.size == 7)
  }

  test("the default is the first option, Left–Right") {
    assert(HandHoldChoice.Default == HandHold.LeftRight)
    assert(HandHoldChoice.label(HandHoldChoice.Default) == "Left–Right")
  }

  test("every option round-trips through its stored value and through its label") {
    for (h, l) <- HandHoldChoice.Options do
      assert(HandHoldChoice.label(h) == l)
      assert(HandHoldChoice.parse(HandHoldChoice.value(h)) == Some(h))
      assert(HandHoldChoice.parse(l) == Some(h))
  }

  test("unknown values are not parsed") {
    assert(HandHoldChoice.parse("") == None)
    assert(HandHoldChoice.parse("Left") == None)
    assert(HandHoldChoice.parse("Nowhere") == None)
  }

  test("Handhaltung sits between the Position and the Step selector in the top bar") {
    val items = TopBar.Items
    val i = items.indexOf(TopBar.Item.HandHold)
    assert(i > 0)
    assert(items(i - 1) == TopBar.Item.Position)
    // Author is inserted after Handhaltung; then the Figure and Element tag filters and the Video dropdown
    assert(items(i + 1) == TopBar.Item.TagFigure)
    assert(items(i + 2) == TopBar.Item.TagElement)
    assert(items(i + 3) == TopBar.Item.Variation)
    assert(TopBar.Item.Variation.label == "Video")
    assert(TopBar.Item.HandHold.label == "Handhaltung")
  }

  test("selecting a value updates the stored state: the selection survives encode/decode") {
    for (h, _) <- HandHoldChoice.Options do
      val s = PlaybackState.Default.copy(handHold = h)
      assert(PlaybackState.decode(PlaybackState.encode(s)).map(_.handHold) == Some(h))
  }

  test("old saved states without a hand hold decode to the default") {
    assert(PlaybackState.decode("v1;bpm=180;beat=1;timing=On1").map(_.handHold) == Some(HandHoldChoice.Default))
    assert(PlaybackState.decode("v1;bpm=180;beat=1;timing=On1;hh=Nowhere").map(_.handHold) == Some(HandHoldChoice.Default))
    assert(!PlaybackState.encode(PlaybackState.Default).contains("hh="))
  }

  test("Handhaltung is available only while the Position dropdown shows Open") {
    assert(HandHoldChoice.isAvailable(Some(Position.Open)))
    assert(!HandHoldChoice.isDisabled(Some(Position.Open)))
    for p <- Position.values if p != Position.Open do
      assert(!HandHoldChoice.isAvailable(Some(p)), s"${p} should disable Handhaltung")
      assert(HandHoldChoice.isDisabled(Some(p)))
    // "Play figure" (no position chosen)
    assert(!HandHoldChoice.isAvailable(None))
    assert(HandHoldChoice.isDisabled(None))
  }

  test("the select's disabled state follows the Position selection and the chosen hold is kept while disabled") {
    // model of the UI: the chosen hold and the disabled flag of the select
    var chosen = HandHoldChoice.Default
    def disabled(position: Option[Position]) = HandHoldChoice.isDisabled(position)
    def select(h: HandHold, position: Option[Position]): Unit = if !disabled(position) then chosen = h

    assert(disabled(None))
    select(HandHold.BothHands, Some(Position.Open))
    assert(chosen == HandHold.BothHands)
    assert(!disabled(Some(Position.Open)))
    // switch away from Open: disabled, value kept
    assert(disabled(Some(Position.Closed)))
    select(HandHold.LeftLeft, Some(Position.Closed)) // a disabled select cannot change the value
    assert(chosen == HandHold.BothHands)
    // back to Open: enabled again, still the stored value
    assert(!disabled(Some(Position.Open)))
    assert(chosen == HandHold.BothHands)
  }

  test("a stored hold survives a reload together with a position that disables the dropdown") {
    val s = PlaybackState.Default.copy(position = Some(Position.Closed), handHold = HandHold.CrossHandsLeftUp)
    val back = PlaybackState.decode(PlaybackState.encode(s)).get
    assert(back.handHold == HandHold.CrossHandsLeftUp)
    assert(HandHoldChoice.isDisabled(back.position))
  }

  test("the legacy German labels still parse to the same holds") {
    assert(HandHoldChoice.parse("links-rechts") == Some(HandHold.LeftRight))
    assert(HandHoldChoice.parse("beide Hände") == Some(HandHold.BothHands))
    assert(HandHoldChoice.parse("über Kreuz links oben") == Some(HandHold.CrossHandsLeftUp))
  }
