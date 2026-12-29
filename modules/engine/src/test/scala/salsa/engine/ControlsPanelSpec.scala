package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class ControlsPanelSpec extends AnyFunSuite:
  test("the Controls bar has no Edit button and no Pivot buttons") {
    assert(!ControlsPanel.HasEditButton)
    assert(!ControlsPanel.HasPivotButtons)
  }

  test("Figur verschieben sits inline in the Controls bar, right below the magnets") {
    val s = ControlsPanel.Sections
    assert(s.contains("move"))
    assert(s.indexOf("move") == s.indexOf("magnets") + 1)
    assert(s.distinct.size == s.size)
  }

  test("the Figur verschieben switch is labelled An / Aus") {
    assert(ControlsPanel.moveFigureLabel(false) == "Figur verschieben: Aus")
    assert(ControlsPanel.moveFigureLabel(true) == "Figur verschieben: An")
  }

  test("the move buttons show only while Figur verschieben is on and the figure supports alignment") {
    assert(!ControlsPanel.moveButtonsVisible(switchOn = false, supported = true))
    assert(ControlsPanel.moveButtonsVisible(switchOn = true, supported = true))
    assert(!ControlsPanel.moveButtonsVisible(switchOn = true, supported = false))
  }

  test("the Controls bar has its own Fußspuren verschieben switch") {
    assert(ControlsPanel.HasFootprintMoveToggle)
    assert(!ControlsPanel.HasEditButton)
  }

  test("the Fußspuren verschieben switch is labelled Aus / An like Figur verschieben") {
    assert(ControlsPanel.moveFootprintsLabel(false) == "Fußspuren verschieben: Aus")
    assert(ControlsPanel.moveFootprintsLabel(true) == "Fußspuren verschieben: An")
    assert(ControlsPanel.moveFootprintsLabel(false).split(":").last == ControlsPanel.moveFigureLabel(false).split(":").last)
    assert(ControlsPanel.moveFootprintsLabel(true).split(":").last == ControlsPanel.moveFigureLabel(true).split(":").last)
  }

  test("Zurücksetzen for the footprint edits shows only while Fußspuren verschieben is on") {
    assert(!ControlsPanel.footprintResetVisible(switchOn = false))
    assert(ControlsPanel.footprintResetVisible(switchOn = true))
  }
