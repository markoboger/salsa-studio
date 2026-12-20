package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class KeyboardShortcutsSpec extends AnyFunSuite with Matchers:
  test("space toggles play / pause outside form fields") {
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BODY", false) shouldBe true
    KeyboardShortcuts.togglesPlayback(" ", "Space", "CANVAS", false) shouldBe true
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BUTTON", false) shouldBe true
    KeyboardShortcuts.togglesPlayback("Spacebar", "", "DIV", false) shouldBe true
    KeyboardShortcuts.togglesPlayback("Enter", "Enter", "BODY", false) shouldBe false
    KeyboardShortcuts.togglesPlayback("a", "KeyA", "BODY", false) shouldBe false
  }
  test("space toggles play / pause on SELECT and BUTTON, and is left alone only in text inputs, textareas and contentEditable") {
    for tag <- Seq("SELECT", "select", "BUTTON") do
      KeyboardShortcuts.togglesPlayback(" ", "Space", tag, false) shouldBe true
      KeyboardShortcuts.swallowsSpace(" ", "Space", tag, false) shouldBe true
    for tag <- Seq("INPUT", "TEXTAREA", "input") do
      KeyboardShortcuts.togglesPlayback(" ", "Space", tag, false) shouldBe false
      KeyboardShortcuts.swallowsSpace(" ", "Space", tag, false) shouldBe false
    KeyboardShortcuts.togglesPlayback(" ", "Space", "DIV", contentEditable = true) shouldBe false
    KeyboardShortcuts.togglesPlayback(" ", "Space", null, false) shouldBe true
  }
  test("no toggle with modifiers or on auto-repeat, but the page never scrolls") {
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BODY", false, ctrl = true) shouldBe false
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BODY", false, alt = true) shouldBe false
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BODY", false, meta = true) shouldBe false
    KeyboardShortcuts.togglesPlayback(" ", "Space", "BODY", false, repeat = true) shouldBe false
    KeyboardShortcuts.swallowsSpace(" ", "Space", "BODY", false) shouldBe true
  }
