package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class StepCounterToggleSpec extends AnyFunSuite:

  test("paused: the step counter shows a play triangle and is labelled Play") {
    assert(StepCounterToggle.icon(playing = false) == StepCounterToggle.Icon.PlayTriangle)
    assert(StepCounterToggle.label(playing = false) == "Play")
    assert(!StepCounterToggle.pressed(playing = false))
  }

  test("playing: the step counter shows two pause bars and is labelled Pause") {
    assert(StepCounterToggle.icon(playing = true) == StepCounterToggle.Icon.PauseBars)
    assert(StepCounterToggle.label(playing = true) == "Pause")
    assert(StepCounterToggle.pressed(playing = true))
  }

  test("each click toggles between paused and playing") {
    var playing = false
    playing = StepCounterToggle.click(playing)
    assert(playing && StepCounterToggle.icon(playing) == StepCounterToggle.Icon.PauseBars)
    playing = StepCounterToggle.click(playing)
    assert(!playing && StepCounterToggle.icon(playing) == StepCounterToggle.Icon.PlayTriangle)
  }
