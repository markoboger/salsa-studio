package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class TopBarSpec extends AnyFunSuite:

  test("the top bar is one row: Salsa Studio, On One, Position, Handhaltung, Step, Richtung, play icon, visibility (Lieder)") {
    assert(
      TopBar.Items == Vector(
        TopBar.Item.Title,
        TopBar.Item.Timing,
        TopBar.Item.Position,
        TopBar.Item.HandHold,
        TopBar.Item.Variation,
        TopBar.Item.Figure,
        TopBar.Item.Travel,
        TopBar.Item.Play,
        TopBar.Item.Visibility,
        TopBar.Item.Camera,
        TopBar.Item.Edit
      )
    )
  }

  test("every top bar item appears exactly once") {
    assert(TopBar.Items.distinct.size == TopBar.Items.size)
    assert(TopBar.Items.toSet == TopBar.Item.values.toSet)
  }

  test("the name stays at the far left of the row") {
    assert(TopBar.Items.head == TopBar.Item.Title)
  }

  test("the hand plane and heel test controls are not in the top bar") {
    val labels = TopBar.Items.map(_.label.toLowerCase)
    for removed <- TopBar.RemovedControls do
      assert(!labels.contains(removed.toLowerCase), s"$removed is still in the top bar")
    assert(!labels.exists(l => l.contains("plane") || l.contains("heel")))
  }

  test("Richtung sits directly after the Step (figure) selector, labelled Richtung") {
    val i = TopBar.Items.indexOf(TopBar.Item.Travel)
    assert(TopBar.Items(i - 1) == TopBar.Item.Figure)
    assert(TopBar.Items(i + 1) == TopBar.Item.Play)
    assert(TopBar.Item.Travel.label == "Richtung")
  }

  test("the play icon sits directly after the Richtung selector and before Lieder (visibility)") {
    val i = TopBar.Items.indexOf(TopBar.Item.Play)
    assert(TopBar.Items(i - 1) == TopBar.Item.Travel)
    assert(TopBar.Items(i + 1) == TopBar.Item.Visibility)
  }

  test("the footprint Edit button sits at the right end of the row, after the visibility group and the camera view, labelled Edit") {
    assert(TopBar.Items.last == TopBar.Item.Edit)
    assert(TopBar.Items(TopBar.Items.size - 2) == TopBar.Item.Camera)
    assert(TopBar.Items(TopBar.Items.size - 3) == TopBar.Item.Visibility)
    assert(TopBar.Item.Camera.label == "Ansicht")
    assert(TopBar.Item.Edit.label == "Edit")
  }

  test("the play icon is labelled Play for accessibility") {
    assert(TopBar.Item.Play.label == "Play")
  }
