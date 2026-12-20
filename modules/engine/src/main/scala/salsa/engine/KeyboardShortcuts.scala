package salsa.engine

/** Global keyboard shortcuts of the studio. The space bar toggles play / pause (like the step counter in the top right),
  * but never while the user types in a form field (input, textarea, select or a contentEditable element, e.g. the
  * editable Leaderboard), never with Ctrl / Alt / Meta (system shortcuts) and never on an auto-repeated key.
  */
object KeyboardShortcuts:
  /** Text-entry tags where Space types a space instead of toggling playback (SELECT and BUTTON toggle Play/Stop). */
  val FormTags: Set[String] = Set("INPUT", "TEXTAREA")

  def isSpace(key: String, code: String): Boolean = key == " " || key == "Spacebar" || code == "Space"

  def inEditableField(targetTag: String, contentEditable: Boolean): Boolean =
    contentEditable || FormTags.contains(Option(targetTag).getOrElse("").toUpperCase)

  def togglesPlayback(key: String, code: String, targetTag: String, contentEditable: Boolean,
      ctrl: Boolean = false, alt: Boolean = false, meta: Boolean = false, repeat: Boolean = false): Boolean =
    isSpace(key, code) && !inEditableField(targetTag, contentEditable) && !ctrl && !alt && !meta && !repeat

  /** A space key outside form fields is always swallowed (no page scroll, no click on a focused button). */
  def swallowsSpace(key: String, code: String, targetTag: String, contentEditable: Boolean): Boolean =
    isSpace(key, code) && !inEditableField(targetTag, contentEditable)
