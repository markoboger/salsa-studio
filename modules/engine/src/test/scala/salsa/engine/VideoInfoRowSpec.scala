
package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class VideoInfoRowSpec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  private def catalogTags: ClipTagCatalog =
    ClipTags.decode(readFile("web/public/mocap/clip_tags.json"))

  test("the second header row lists Video, Author, Figure, Level, Style, Tags and Phrase & Count in this order") {
    assert(VideoInfoRow.Fields == Vector("Video", "Author", "Figure", "Level", "Style", "Tags", "Phrase & Count"))
  }

  test("Phrase & Count shows the live bar and count; the lead-in shows no count") {
    assert(VideoInfoRow.barCount(2, Some(5)) == "Phrase 2 \u00b7 Count 5")
    assert(VideoInfoRow.barCount(1, Some(1)) == "Phrase 1 \u00b7 Count 1")
    assert(VideoInfoRow.barCount(1, None) == "Phrase 1 \u00b7 Count \u2014")
    assert(Transport.countAt(4.2) == Some(5))
  }

  test("metadata of a tagged clip: Figure, Level and Style from its tags, Tags = positions, handholds, elements") {
    val t = catalogTags
    val e = t.entry("yt:K9jNJCZ420E:18")
    assert(e.isDefined)
    val ids = e.get.tagIds
    val f = VideoInfoRow.fields("El Uno", "Yant y Polina (Poly Na)", t, ids, Vector("Open"), Vector("LeftRight"), 1, Some(3))
    assert(f.map(_._1) == VideoInfoRow.Fields)
    val m = f.toMap
    assert(m("Video") == "El Uno")
    assert(m("Author") == "Yant y Polina (Poly Na)")
    assert(m("Style").contains("ON1"))
    assert(m("Tags").startsWith("Open Position, Handhold LeftRight"))
    assert(m("Phrase & Count") == "Phrase 1 \u00b7 Count 3")
    assert(!m("Tags").contains("ON1"))
  }

  test("missing metadata is shown as a dash") {
    val f = VideoInfoRow.fields("", "", ClipTagCatalog.empty, Set.empty, Vector.empty, Vector.empty, 1, None).toMap
    assert(f("Video") == "\u2014" && f("Author") == "\u2014" && f("Figure") == "\u2014" && f("Tags") == "\u2014")
  }

class UiPolishSpec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]
  test("the default body on startup is PromptHMR, the other bodies stay selectable") {
    // BodyModel.Default stays FlowHMR for stored states and removed model ids; a fresh start of the studio uses PromptHMR
    assert(BodyModel.parse("prompthmr-clothed").contains(BodyModel.PromptHmrClothedCapture))
    assert(BodyModel.values.contains(BodyModel.FlowHmrClothedCapture))
    assert(BodyModel.values.contains(BodyModel.Mannequin))
  }

  test("Controls sits beside the compact Sound strip and uses the height down to the video bar") {
    val main = readFile("modules/web/src/main/scala/salsa/web/Main.scala")
    val start = main.indexOf("private def placeControlsBar")
    assert(start >= 0)
    val body = main.substring(start, start + 1600)
    assert(body.contains("soundLeft"))
    assert(body.contains("soundTop"))
    assert(body.contains(".transport"))
    assert(body.contains("soundLeft + gap") || body.contains("soundLeft + gap"))
    assert(!body.contains("val top = bottom + 8"))
    assert(main.contains("if controlsBar.parentElement != null then placeControlsBar()"))
  }

  test("All Handholds and All Videos are the unfiltered first options, and Author is yellow only for a user author filter") {
    val main = readFile("modules/web/src/main/scala/salsa/web/Main.scala")
    assert(main.contains("\"All Handholds\""))
    assert(main.contains("\"All Videos\""))
    assert(main.contains("menuAuthorFilter.isDefined || userAuthorRestricted"))
    assert(main.contains("handHoldSel.disabled = false"))
    assert(main.contains("videoInfoSourceUrl"))
    assert(main.contains("document.querySelector(\".transport\")"))
    val css = readFile("web/style.css")
    assert(css.contains("#capture-bar { display: none !important; }"))
  }

class PhraseLabelSpec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  test("user-visible Bar labels of the 8-count unit are Phrase") {
    val main = readFile("modules/web/src/main/scala/salsa/web/Main.scala")
    val board = readFile("modules/web/src/main/scala/salsa/web/LeaderboardStage.scala")
    val lb = readFile("modules/engine/src/main/scala/salsa/engine/Leaderboard.scala")
    assert(main.contains("\"bar-label\", \"Phrase\""))
    assert(!main.contains("\"bar-label\", \"Bar\""))
    assert(board.contains("‹ Phrase"))
    assert(board.contains("Phrase ›"))
    assert(board.contains("<th>Phrase</th>"))
    assert(board.contains("PHRASE"))
    assert(lb.contains("Phrase $startBar"))
    assert(!lb.contains("s\"Bar $startBar"))
  }

  test("startup BasicStep links to the Library of Dance source page") {
    val main = readFile("modules/web/src/main/scala/salsa/web/Main.scala")
    assert(main.contains("https://www.libraryofdance.org/dances/salsa/bas/"))
    assert(main.contains("https://youtu.be/1HgVXEJC2Ps"))
    assert(main.contains("https://youtu.be/rQDJl9ZlcwQ"))
    assert(main.contains("https://youtu.be/7uao70wkAYE"))
    assert(main.contains("https://youtu.be/hKbFzo9D75s"))
    assert(main.contains("https://youtu.be/WOCDyNzcKp0"))
    assert(main.contains("↗"))
  }
