package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The bar selection before the counts 1-8 (contiguous ranges) and the collapsible bars (Menu, Sound, Video, Steps, Camera). */
class BarUiSpec extends AnyFunSuite with Matchers:
  import BarButton.{click, Range}

  test("defaults: nothing selected for steps with a video, the single bar for steps without a video") {
    BarButton.defaultRange("BasicStep") shouldBe None
    BarButton.defaultRange("Crossbody Lead") shouldBe None
    for step <- Seq("Koordination", "Cucaracha", "Guapea") do
      BarButton.defaultRange(step) shouldBe Some((1, 1))
      BarButton.bars(step, 4) shouldBe 1
    BarButton.bars("Crossbody Lead", 4) shouldBe 4
    BarButton.bars("BasicStep", 4) shouldBe 4
  }

  test("contiguous range: start with nothing, extend outwards, shrink at the boundaries, clear the only bar") {
    click(None, 2, 4) shouldBe Some((2, 2))
    click(Some((1, 1)), 3, 4) shouldBe Some((1, 3))
    click(Some((3, 3)), 4, 4) shouldBe Some((3, 4))
    click(Some((1, 2)), 4, 4) shouldBe Some((1, 4))
    click(Some((3, 4)), 1, 4) shouldBe Some((1, 4))
    click(Some((2, 2)), 2, 4) shouldBe None
    click(Some((1, 3)), 3, 4) shouldBe Some((1, 2))
    click(Some((1, 3)), 1, 4) shouldBe Some((2, 3))
    click(Some((1, 4)), 2, 4) shouldBe Some((1, 2)) // interior: shrink to [start..b]
    click(Some((2, 4)), 3, 4) shouldBe Some((2, 3))
    BarButton.counts(None) shouldBe None
    BarButton.counts(Some((2, 3))) shouldBe Some((9, 24))
    BarButton.counts(Some((3, 4))) shouldBe Some((17, 32))
    BarButton.rangeOfCounts(9, 24, 4) shouldBe Some((2, 3))
    BarButton.rangeOfCounts(1, 32, 4) shouldBe None
    BarButton.rangeOfCounts(5, 16, 4) shouldBe None
  }

  test("collapsible bars: on a phone all bars start collapsed and opening one closes the others") {
    CollapsibleBars.isNarrow(390) shouldBe true
    CollapsibleBars.isNarrow(1440) shouldBe false
    val phone = CollapsibleBars.defaultState(narrow = true)
    phone.values.forall(!_) shouldBe true
    val menu = CollapsibleBars.toggle(phone, UiBar.Menu, narrow = true)
    menu(UiBar.Menu) shouldBe true
    menu.filter(_._1 != UiBar.Menu).values.forall(!_) shouldBe true
    val sound = CollapsibleBars.toggle(menu, UiBar.Sound, narrow = true)
    sound(UiBar.Sound) shouldBe true
    sound(UiBar.Menu) shouldBe false
    CollapsibleBars.toggle(sound, UiBar.Sound, narrow = true)(UiBar.Sound) shouldBe false
    CollapsibleBars.closeMenu(menu)(UiBar.Menu) shouldBe false
  }

  test("collapsible bars: on a wide screen all bars start open and fold independently") {
    val wide = CollapsibleBars.defaultState(narrow = false)
    wide.values.forall(identity) shouldBe true
    val s = CollapsibleBars.toggle(wide, UiBar.Video, narrow = false)
    s(UiBar.Video) shouldBe false
    s(UiBar.Steps) shouldBe true
  }
