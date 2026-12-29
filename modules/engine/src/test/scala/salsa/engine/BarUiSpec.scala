package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Variant B ("Bar Strip with Range Bracket") bar selection before the counts 1-8 and the collapsible bars
  * (Menu, Sound, Video, Steps, Camera). */
class BarUiSpec extends AnyFunSuite with Matchers:
  import BarButton.{Range, TapResult, dragStart, dragEnd, stepStart, stepEnd, tap, barAtX, beatOfBar, reanchorBeat}

  test("defaults: full clip selected (1..N) for steps with a video, single bar (1..1) without handles for steps without a video") {
    BarButton.defaultRange("BasicStep", 4) shouldBe Range(1, 4)
    BarButton.defaultRange("Crossbody Lead", 4) shouldBe Range(1, 4)
    BarButton.showHandles(4) shouldBe true
    BarButton.showHandles(1) shouldBe false
    for step <- Seq("Koordination", "Cucaracha", "Guapea") do
      BarButton.defaultRange(step, 4) shouldBe Range(1, 1)
      BarButton.bars(step, 4) shouldBe 1
    BarButton.bars("Crossbody Lead", 4) shouldBe 4
    BarButton.bars("BasicStep", 4) shouldBe 4
  }

  test("dragging left and right handles narrows and widens the contiguous range without crossing") {
    val full = Range(1, 4)
    dragStart(full, 2, 4) shouldBe Range(2, 4)
    dragEnd(Range(2, 4), 3, 4) shouldBe Range(2, 3)
    // handles cannot cross each other or leave 1..bars
    dragStart(Range(2, 3), 4, 4) shouldBe Range(3, 3)
    dragStart(Range(2, 3), 0, 4) shouldBe Range(1, 3)
    dragEnd(Range(2, 3), 1, 4) shouldBe Range(2, 2)
    dragEnd(Range(2, 3), 6, 4) shouldBe Range(2, 4)
    // keyboard step adjustments
    stepStart(Range(2, 3), -1, 4) shouldBe Range(1, 3)
    stepStart(Range(2, 3), +1, 4) shouldBe Range(3, 3)
    stepStart(Range(3, 3), +1, 4) shouldBe Range(3, 3)
    stepEnd(Range(2, 3), +1, 4) shouldBe Range(2, 4)
    stepEnd(Range(2, 3), -1, 4) shouldBe Range(2, 2)
    stepEnd(Range(2, 2), -1, 4) shouldBe Range(2, 2)
    // full clip reset and count conversion
    BarButton.fullClip(4) shouldBe Range(1, 4)
    BarButton.counts(Range(1, 4), 4) shouldBe None
    BarButton.counts(Range(2, 3), 4) shouldBe Some((9, 24))
    BarButton.counts(Range(3, 4), 4) shouldBe Some((17, 32))
    BarButton.rangeOfCounts(9, 24, 4) shouldBe Range(2, 3)
    BarButton.rangeOfCounts(1, 32, 4) shouldBe Range(1, 4)
    BarButton.rangeOfCounts(5, 16, 4) shouldBe Range(1, 2)
  }

  test("tapping a bar chip jumps to that bar and expands the range only when outside [from..to]") {
    tap(Range(1, 4), 2, 4) shouldBe TapResult(Range(1, 4), 2)
    tap(Range(2, 3), 2, 4) shouldBe TapResult(Range(2, 3), 2)
    tap(Range(2, 3), 3, 4) shouldBe TapResult(Range(2, 3), 3)
    tap(Range(2, 3), 1, 4) shouldBe TapResult(Range(1, 3), 1)
    tap(Range(2, 3), 4, 4) shouldBe TapResult(Range(2, 4), 4)
    tap(Range(1, 1), 3, 4) shouldBe TapResult(Range(1, 3), 3)
    beatOfBar(Range(1, 4), 2) shouldBe 8.0
    beatOfBar(Range(2, 4), 2) shouldBe 0.0
    beatOfBar(Range(2, 4), 4) shouldBe 16.0
  }

  test("pointer X mapping and beat re-anchoring across range changes") {
    barAtX(-10, 120, 4) shouldBe 1
    barAtX(10, 120, 4) shouldBe 1
    barAtX(45, 120, 4) shouldBe 2
    barAtX(75, 120, 4) shouldBe 3
    barAtX(110, 120, 4) shouldBe 4
    barAtX(200, 120, 4) shouldBe 4
    barAtX(10, 0, 4) shouldBe 1

    // playing bar 2 beat +2.5 inside 1..4 -> stays on bar 2 beat +2.5 when narrowing to 1..3 or 2..4
    reanchorBeat(Range(1, 4), Range(1, 3), 10.5, looped = true) shouldBe 10.5 +- 1e-9
    reanchorBeat(Range(1, 4), Range(2, 4), 10.5, looped = true) shouldBe 2.5 +- 1e-9
    // playing bar 2 inside 1..4 -> clamps to start of bar 3 when narrowing to 3..4
    reanchorBeat(Range(1, 4), Range(3, 4), 10.5, looped = true) shouldBe 0.0 +- 1e-9
    // playing bar 4 inside 1..4 -> clamps to start of bar 2 when narrowing to 1..2
    reanchorBeat(Range(1, 4), Range(1, 2), 26.0, looped = true) shouldBe 8.0 +- 1e-9
    // lead-in beat (-1.0) maps cleanly to start of range
    reanchorBeat(Range(1, 4), Range(2, 4), -1.0, looped = true) shouldBe 0.0 +- 1e-9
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

  test("collapsible bars: on a wide screen all bars start open except Controls and Sound, which start collapsed, and fold independently") {
    val wide = CollapsibleBars.defaultState(narrow = false)
    wide.filter((b, _) => b != UiBar.Controls && b != UiBar.Sound).values.forall(identity) shouldBe true
    wide(UiBar.Controls) shouldBe false
    wide(UiBar.Sound) shouldBe false
    // a click opens them
    CollapsibleBars.toggle(wide, UiBar.Controls, narrow = false)(UiBar.Controls) shouldBe true
    CollapsibleBars.toggle(wide, UiBar.Sound, narrow = false)(UiBar.Sound) shouldBe true
    val s = CollapsibleBars.toggle(wide, UiBar.Video, narrow = false)
    s(UiBar.Video) shouldBe false
    s(UiBar.Steps) shouldBe true
  }

  test("Spot Turn and She Goes, He Goes, She Goes expose multi-bar selection via BarButton") {
    BarButton.bars("Spot Turn", 3) shouldBe 3
    BarButton.defaultRange("Spot Turn", 3) shouldBe BarButton.Range(1, 3)
    BarButton.bars("She Goes, He Goes, She Goes", 3) shouldBe 3
    BarButton.defaultRange("She Goes, He Goes, She Goes", 3) shouldBe BarButton.Range(1, 3)
  }

  test("Behind-the-Back Hand Change, Spot Turn and Inside Turn expose 4-bar selection via BarButton") {
    BarButton.bars("Behind-the-Back Hand Change, Spot Turn", 4) shouldBe 4
    BarButton.defaultRange("Behind-the-Back Hand Change, Spot Turn", 4) shouldBe BarButton.Range(1, 4)
    BarButton.bars("Inside Turn", 4) shouldBe 4
    BarButton.defaultRange("Inside Turn", 4) shouldBe BarButton.Range(1, 4)
    BarButton.hasVideo("Koordination") shouldBe false
  }
