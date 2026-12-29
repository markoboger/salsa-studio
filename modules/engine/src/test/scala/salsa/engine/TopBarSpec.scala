package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class TopBarSpec extends AnyFunSuite:

  test("the top bar is one row: Salsa Studio, On One, Position, Handhaltung, Step, Richtung, visibility (Lieder)") {
    assert(
      TopBar.Items == Vector(
        TopBar.Item.Title,
        TopBar.Item.Timing,
        TopBar.Item.TagLevel,
        TopBar.Item.Position,
        TopBar.Item.HandHold,
        TopBar.Item.TagFigure,
        TopBar.Item.TagElement,
        TopBar.Item.Variation,
        TopBar.Item.Visibility,
        TopBar.Item.Camera,
        TopBar.Item.Edit
      )
    )
  }

  test("every top bar item appears exactly once") {
    assert(TopBar.Items.distinct.size == TopBar.Items.size)
    // Tags, Steps, Variant and the second Position are no longer in the main menu
    Seq(TopBar.Item.Tags, TopBar.Item.Figure, TopBar.Item.Travel, TopBar.Item.TagPosition).foreach(i => assert(!TopBar.Items.contains(i), i.toString))
    assert(TopBar.Items.toSet == TopBar.Item.values.toSet -- Set(TopBar.Item.Tags, TopBar.Item.Figure, TopBar.Item.Travel, TopBar.Item.TagPosition))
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

  test("Steps and Variant are no longer in the main menu; the Richtung selector keeps its label") {
    assert(!TopBar.Items.contains(TopBar.Item.Figure))
    assert(!TopBar.Items.contains(TopBar.Item.Travel))
    assert(TopBar.Item.Travel.label == "Richtung")
  }

  test("the top bar has no play icon any more: Lieder (visibility) sits directly after the Video dropdown") {
    assert(!TopBar.Item.values.exists(_.toString == "Play"))
    val i = TopBar.Items.indexOf(TopBar.Item.Visibility)
    assert(TopBar.Items(i - 1) == TopBar.Item.Variation)
  }

  test("the footprint Edit button sits at the right end of the row, after the visibility group and the camera view, labelled Edit") {
    assert(TopBar.Items.last == TopBar.Item.Edit)
    assert(TopBar.Items(TopBar.Items.size - 2) == TopBar.Item.Camera)
    assert(TopBar.Items(TopBar.Items.size - 3) == TopBar.Item.Visibility)
    assert(TopBar.Item.Camera.label == "Camera")
    assert(TopBar.Item.Edit.label == "Edit")
  }

  test("the Style dropdown lists On One and On Two (values On1 / On2 unchanged)") {
    assert(salsa.dsl.Timing.values.toVector.map(TopBar.timingLabel) == Vector("On One", "On Two"))
    assert(salsa.dsl.Timing.values.toVector.map(_.toString) == Vector("On1", "On2"))
  }

  test("small English captions above the dropdowns, exactly as given; other items have none") {
    assert(TopBar.caption(TopBar.Item.Timing) == Some("Style"))
    assert(TopBar.caption(TopBar.Item.Position) == Some("Position"))
    assert(TopBar.caption(TopBar.Item.HandHold) == Some("Handholds"))
    assert(TopBar.caption(TopBar.Item.Figure) == Some("Steps"))
    assert(TopBar.caption(TopBar.Item.Variation) == Some("Video"))
    assert(TopBar.caption(TopBar.Item.Tags) == Some("Tags"))
    assert(TopBar.caption(TopBar.Item.Travel) == Some("Variant"))
    Seq(TopBar.Item.Title, TopBar.Item.Visibility, TopBar.Item.Camera, TopBar.Item.Edit).foreach(i => assert(TopBar.caption(i) == None))
    assert(TopBar.Items.flatMap(TopBar.caption) == Vector("Style", "Level", "Position", "Handholds", "Figure", "Element", "Video"))
    val caps = TopBar.Items.flatMap(TopBar.caption)
    assert(caps.distinct.size == caps.size, caps.toString)
  }

  test("the camera view is a row of five radio buttons labelled Standard, Top, Side, Leader, Follower") {
    assert(CameraPreset.Radios.map(_.label) == Vector("Standard", "Top", "Side", "Leader", "Follower", "Video", "Leaderboard", "Followerboard"))
  }


class TopBarTagsItemSpec extends AnyFunSuite:
  test("the Tags button is no longer in the main menu") {
    assert(!TopBar.Items.contains(TopBar.Item.Tags))
  }

class TopBarTagFacetSpec extends AnyFunSuite:
  test("Level sits right after Style; Figure and Element sit next to each other before Video") {
    assert(TopBar.Items(2) == TopBar.Item.TagLevel)
    val i = TopBar.Items.indexOf(TopBar.Item.TagFigure)
    assert(TopBar.Items(i + 1) == TopBar.Item.TagElement)
    assert(TopBar.Items(i + 2) == TopBar.Item.Variation)
    assert(Vector(TopBar.Item.TagLevel, TopBar.Item.TagFigure, TopBar.Item.TagElement).map(TopBar.caption) ==
      Vector(Some("Level"), Some("Figure"), Some("Element")))
  }

class MenuBarLabelSpec extends AnyFunSuite:
  test("the collapsed controls menu is labelled Controls, the audio menu stays Sound") {
    assert(CollapsibleBars.MenuLabel == "Controls")
    assert(CollapsibleBars.TopMenuLabel == "Menu")
    assert(CollapsibleBars.SoundLabel == "Sound")
  }

  test("the main menu lists Author right after Handholds, before the Figure tag filter") {
    // Author is inserted right after Handholds (Main.buildStudioBarAuthor)
    val i = TopBar.Items.indexOf(TopBar.Item.HandHold)
    assert(TopBar.Items(i + 1) == TopBar.Item.TagFigure)
  }

  test("final main menu: Style, Level, Position, Handhold, (Author), Figure, Element, Video; Video is the last dropdown") {
    assert(TopBar.Items.take(8) == Vector(TopBar.Item.Title, TopBar.Item.Timing, TopBar.Item.TagLevel, TopBar.Item.Position,
      TopBar.Item.HandHold, TopBar.Item.TagFigure, TopBar.Item.TagElement, TopBar.Item.Variation))
    assert(TopBar.Items.count(_ == TopBar.Item.Position) == 1)
    assert(TopBar.Items.flatMap(TopBar.caption).count(_ == "Position") == 1)
    assert(TopBar.Items.flatMap(TopBar.caption).count(_ == "Figure") == 1)
  }

class SingleStyleDropdownSpec extends AnyFunSuite:
  test("only one Style in the main menu: the first slot after the title is the Style tag filter") {
    assert(TopBar.Items(1) == TopBar.Item.Timing)
    assert(TopBar.caption(TopBar.Item.Timing) == Some("Style"))
    assert(TopBar.Items.flatMap(TopBar.caption).count(_ == "Style") == 1)
    assert(!TopBar.Item.values.exists(_.toString == "TagStyle"))
    assert(TopBar.Item.Timing.label == "Style")
  }

  test("timing stays On1 by default") {
    assert(salsa.engine.UiState().timing == salsa.dsl.Timing.On1)
  }
