package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The migrated "Bar" button before the counts 1-8 and the collapsible bars (Menu, Sound, Video, Steps). */
class BarUiSpec extends AnyFunSuite with Matchers:

  test("Bar button: off by default for steps with a video, on for steps without a video; steps without a video have one bar") {
    BarButton.defaultOn("BasicStep") shouldBe false
    BarButton.defaultOn("Crossbody Lead") shouldBe false
    for step <- Seq("Koordination", "Cucaracha", "Guapea") do
      BarButton.defaultOn(step) shouldBe true
      BarButton.bars(step, 4) shouldBe 1
    BarButton.bars("Crossbody Lead", 4) shouldBe 4
    BarButton.bars("BasicStep", 4) shouldBe 4
  }

  test("Bar button: a click switches on (bar 1), then through the bars, then off") {
    BarButton.click(false, 1, 4) shouldBe (true, 1)
    BarButton.click(true, 1, 4) shouldBe (true, 2)
    BarButton.click(true, 3, 4) shouldBe (true, 4)
    BarButton.click(true, 4, 4) shouldBe (false, 1)
    // one bar: on, off
    BarButton.click(false, 1, 1) shouldBe (true, 1)
    BarButton.click(true, 1, 1) shouldBe (false, 1)
    BarButton.label(false, 1, 4) shouldBe "Bar"
    BarButton.label(true, 2, 4) shouldBe "Bar 2"
    BarButton.label(true, 1, 1) shouldBe "Bar"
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
