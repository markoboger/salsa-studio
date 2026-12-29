package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.{Dancer, HandHold, Position}

class ClipTurnAnnotationSpec extends AnyFunSuite:

  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  private lazy val catalog: ClipTurnCatalog =
    ClipTurnCatalog.decode(readFile("web/public/mocap/clip_turns.json"))

  test("clip_turns.json decodes with motion-detected turns for YouTube clips and built-in takes") {
    assert(catalog.entries.size >= 270)
    assert(catalog.entries.values.map(_.turns.size).sum >= 2400)
    assert(catalog.entry("take:spot-turn").isDefined)
    assert(catalog.entry("take:she-goes").isDefined)
    assert(catalog.entry("yt:salsaventura:02").isDefined)
    // Basic Step has no turns
    assert(catalog.turnsForClip("take:basic").isEmpty)
  }

  test("calibrated built-in takes annotate expected Phrases, directions, amounts, and start counts") {
    val spotP2 = catalog.byPhrase("take:spot-turn").getOrElse(2, Vector.empty)
    assert(spotP2.size == 1)
    assert(spotP2.head.dancer == Dancer.Follower)
    assert(spotP2.head.direction == "right")
    assert(spotP2.head.amount == "full")
    assert(spotP2.head.startCount == 3)
    assert(spotP2.head.label == "Follower: Full Turn Right (on 3)")

    val sheP2 = catalog.byPhrase("take:she-goes").getOrElse(2, Vector.empty)
    assert(sheP2.exists(t => t.dancer == Dancer.Follower && t.direction == "right" && t.amount == "full" && t.startCount == 3))
    val leaderTurn = sheP2.find(_.dancer == Dancer.Leader)
    assert(leaderTurn.isDefined)
    assert(leaderTurn.get.direction == "right")
    assert(leaderTurn.get.amount == "full")
    assert(leaderTurn.get.startCount == 7)
    assert(leaderTurn.get.spansPhrases)
    assert(leaderTurn.get.endPhrase == 3)
    assert(leaderTurn.get.label == "Leader: Full Turn Right (on 7, →P3)")

    val cblP2 = catalog.byPhrase("take:crossbody-lead").getOrElse(2, Vector.empty)
    assert(cblP2.exists(t => t.dancer == Dancer.Leader && t.direction == "left" && t.amount == "half" && t.startCount == 5))
    assert(cblP2.exists(t => t.dancer == Dancer.Follower && t.direction == "left" && t.amount == "half" && t.startCount == 5))
  }

  test("clipIdOfFigureName resolves YouTube board keys and built-in take names") {
    assert(ClipTurnCatalog.clipIdOfFigureName("yt:salsaventura:02 · Salsaventura · Single Right Turn") == "yt:salsaventura:02")
    assert(ClipTurnCatalog.clipIdOfFigureName("Spot Turn") == "take:spot-turn")
    assert(ClipTurnCatalog.clipIdOfFigureName("Crossbody Lead") == "take:crossbody-lead")
    assert(ClipTurnCatalog.clipIdOfFigureName("BasicStep") == "take:basic")
  }

  test("applyTo attaches barTurns while preserving existing Move, Position, and Handhold Phrase annotations") {
    val rows = LeaderboardTable.fromCaptured(figureName = "Spot Turn", totalCounts = 24, prints = Vector.empty, reviews = Vector.empty, dslExceptions = FootstepReview.NoExceptions, edits = LeaderboardEdits.Empty, activeBeat = None).rows
    val base = LeaderboardTable(
      figureName = "Spot Turn",
      rows = rows,
      barMoves = Map(1 -> "Basic", 2 -> "Spot Turn", 3 -> "Basic"),
      barStartPositions = Map(1 -> Some(Position.Open), 2 -> Some(Position.Open)),
      barStartHandHolds = Map(1 -> Some(HandHold.LeftRight), 2 -> Some(HandHold.LeftRight))
    )
    val annotated = catalog.applyTo(base)
    assert(annotated.barStartPosition(2).contains(Position.Open))
    assert(annotated.barStartHandHold(2).contains(HandHold.LeftRight))
    assert(annotated.moveOf(2) == "Spot Turn")
    assert(annotated.barTurnsLabel(1).isEmpty)
    assert(annotated.barTurnsLabel(2) == "Follower: Full Turn Right (on 3)")
    assert(annotated.barHeaderLabel(2).contains("Spot Turn"))
    assert(annotated.barHeaderLabel(2).contains("Open"))
    assert(annotated.barHeaderLabel(2).contains("Follower: Full Turn Right (on 3)"))
  }
