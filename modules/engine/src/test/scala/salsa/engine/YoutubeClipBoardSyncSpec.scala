package salsa.engine

import org.scalatest.BeforeAndAfterEach
import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.{HandHold, Position}

class YoutubeClipBoardSyncSpec extends AnyFunSuite with BeforeAndAfterEach:
  override protected def afterEach(): Unit =
    YoutubeTrainingClips.registerExtraClips(Vector.empty)
    super.afterEach()

  private val yant = YoutubeTrainingClips.All.find(_.id == "yt:K9jNJCZ420E:01").get
  private val joseSpot = YoutubeTrainingClips.All.find(c => c.id.startsWith("yt:ekuRErhF_l4") && c.onScreenLabel == "Spot Turn")

  private def ddEntry(id: String, start: Option[Double], end: Option[Double], dur: Double = 27.2355) =
    id -> TrainingMocapEntry(id, s"mocap/training_prompthmr/dance_dojo_on1/x_prompthmr_smplx_clothed.glb", dur, 23.976,
      start, end)

  test("a YouTube clip is its own board figure, never the previously selected Library of Dance take or DSL figure") {
    for (active, take, sel) <- Seq(
        (true, CaptureTake.CrossbodyLead, "BasicStep"),
        (true, CaptureTake.BasicStep, "BasicStep"),
        (true, CaptureTake.SpotTurn, "Guapea"),
        (false, CaptureTake.BasicStep, "Koordination"))
    do
      val name = YoutubeClipBoard.activeFigureName(Some(yant), active, take, sel)
      assert(name == YoutubeClipBoard.boardKey(yant))
      assert(name != sel && name != take.label)
      assert(YoutubeClipBoard.isYoutubeBoardKey(name))
      assert(CaptureTake.parse(name).isEmpty)
  }

  test("without a YouTube clip the board figure stays the Library of Dance take or the DSL figure") {
    assert(YoutubeClipBoard.activeFigureName(None, true, CaptureTake.CrossbodyLead, "BasicStep") == "Crossbody Lead")
    assert(YoutubeClipBoard.activeFigureName(None, true, CaptureTake.BasicStep, "BasicStep") == "BasicStep")
    assert(YoutubeClipBoard.activeFigureName(None, false, CaptureTake.SpotTurn, "Guapea") == "Guapea")
  }

  test("board keys are unique per clip and the displayed title names author and clip") {
    val keys = YoutubeTrainingClips.All.map(YoutubeClipBoard.boardKey)
    assert(keys.distinct.size == keys.size)
    assert(YoutubeClipBoard.displayName(YoutubeClipBoard.boardKey(yant)) == s"${yant.author} · ${yant.menuLabel}")
    assert(YoutubeClipBoard.displayName("Crossbody Lead") == "Crossbody Lead")
    joseSpot.foreach { c =>
      // a clip labelled like a Library of Dance take never shares its board key
      assert(YoutubeClipBoard.boardKey(c) != "Spot Turn")
      assert(CaptureTake.parse(YoutubeClipBoard.boardKey(c)).isEmpty)
    }
  }

  test("YouTube clips get their own known start position and handhold on the bar header") {
    val key = YoutubeClipBoard.boardKey(yant)
    val rows = (0 until 8).toVector.map { k =>
      LeaderboardRow(bar = 1, count = k + 1, beat = k, stepNumber = None, category = "Step", foot = None,
        expectedFoot = None, exception = false, ruleStatus = LeaderboardRuleStatus.Valid, note = "", edited = false)
    }
    val t = LeaderboardTable(key, rows)
    val out = YoutubeClipBoard.withKnownStartState(t)
    val (pos, hold) = YoutubeClipBoard.knownStartState(yant)
    assert(pos.contains(Position.Closed)) // "Bàsico (cerrado)"
    assert(out.barStartPosition(1) == pos)
    // closed embrace: no hand-to-hand hold, so the header shows the position only
    assert(hold.isEmpty)
    assert(out.barStartHandHold(1).isEmpty)
    val open = YoutubeTrainingClips.All.find(_.id == "yt:K9jNJCZ420E:02").get
    val (openPos, openHold) = YoutubeClipBoard.knownStartState(open)
    assert(openPos.contains(Position.Open) && openHold.contains(HandHold.LeftRight))
    val openOut = YoutubeClipBoard.withKnownStartState(t.copy(figureName = YoutubeClipBoard.boardKey(open)))
    assert(openOut.barStartPosition(1).contains(Position.Open))
    assert(openOut.barStartHandHold(1).contains(HandHold.LeftRight))
    assert(openOut.barStartStateLabel(1) == "Open, " + HandHoldChoice.label(HandHold.LeftRight))
    assert(out.barStartStateLabel(1).startsWith("Closed"))
    // Library of Dance tables are untouched
    val lib = LeaderboardTable("Crossbody Lead", rows)
    assert(YoutubeClipBoard.withKnownStartState(lib) == lib)
  }

  test("Dance Dojo and further Library of Dance clips loop their video on the PromptHMR track range from the index") {
    val index = Map(
      ddEntry("yt:dance_dojo_on1:01", Some(2.5025), Some(29.7797)),
      ddEntry("yt:dance_dojo_on1:02", None, None, 48.7487),
      "yt:library_of_dance_more:tin" -> TrainingMocapEntry("yt:library_of_dance_more:tin",
        "mocap/training_prompthmr/library_of_dance_more/x.glb", 12.0, 30.0, Some(1.5), Some(13.6))
    )
    val clips = ExtraTrainingClips.finishedClips(index)
    val d1 = clips.find(_.id == "yt:dance_dojo_on1:01").get
    assert(math.abs(d1.startSec - 2.5025) < 1e-9)
    assert(math.abs(d1.endSec - 29.7797) < 1e-9)
    // index without track range: old behaviour (0 .. GLB duration)
    val d2 = clips.find(_.id == "yt:dance_dojo_on1:02").get
    assert(d2.startSec == 0.0 && math.abs(d2.endSec - 48.7487) < 1e-9)
    val tin = clips.find(_.id == "yt:library_of_dance_more:tin").get
    assert(tin.startSec == 1.5 && tin.endSec == 13.6)
  }

  test("PromptHmrTrainingIndex parses fps, startSec and endSec and stays compatible with old entries") {
    val json =
      """{"clips": {
        |  "yt:dance_dojo_on1:01": {"asset": "a.glb", "durationSeconds": 27.2355, "fps": 23.976023976023978,
        |     "batch": "dance_dojo_on1", "source": "prompthmr", "startSec": 2.5025, "endSec": 29.7797},
        |  "yt:K9jNJCZ420E:01": {"asset": "b.glb", "durationSeconds": 8.04, "fps": 25.0}
        |}}""".stripMargin
    val d = PromptHmrTrainingIndex.decode(json)
    assert(d.size == 2)
    val e = d("yt:dance_dojo_on1:01")
    assert(math.abs(e.fps - 23.976023976023978) < 1e-9)
    assert(e.startSec.contains(2.5025) && e.endSec.contains(29.7797))
    assert(d("yt:K9jNJCZ420E:01").startSec.isEmpty && d("yt:K9jNJCZ420E:01").endSec.isEmpty)
  }

  test("the YouTube clip loop covers the whole mocap clip instead of dropping the last partial bar") {
    val base = salsa.dsl.Figure("TestBasic", Vector(salsa.dsl.Segment(Position.Closed, salsa.dsl.Holds.Empty,
      Vector.fill(8)(salsa.dsl.Pause))))
    for dur <- Seq(8.04, 12.56, 27.2355, 60.9359, 1.6) do
      val entry = TrainingMocapEntry(yant.id, yant.gvhmrClothedAsset, dur, 25.0)
      val cf = TrainingMocapIndex.toCapturedFigureCoveringClip(yant, entry, base)
      val n = cf.playedCounts.length
      val loopEnd = n * cf.binding.secondsPerCount
      assert(math.abs(loopEnd - dur) < 1e-9, s"$dur: loop $loopEnd")
      assert(n >= 8)
      assert(cf.controls.loop)
      assert(cf.clipTimeAt(0.0) == 0.0)
      // just before the seam the clip is at its end; at the seam it starts over
      assert(math.abs(cf.clipTimeAt(n - 1e-6) - dur) < 1e-4)
      assert(cf.clipTimeAt(n.toDouble) == 0.0)
  }

  test("YouTube target time is clip start plus mocap clip time") {
    val dd = yant.copy(startSec = 2.5025, endSec = 29.7797)
    assert(math.abs(YoutubeClockSync.targetTime(dd, 0.0, 27.2355) - 2.5025) < 1e-9)
    // GLB duration 27.2355 vs range 27.2772: scaled by less than 0.2 %
    val t = YoutubeClockSync.targetTime(dd, 10.0, 27.2355)
    assert(math.abs(t - (2.5025 + 10.0)) < 0.02)
    assert(math.abs(YoutubeClockSync.targetTime(dd, 27.2355, 27.2355) - 29.7797) < 1e-6)
    // training_84: configured YouTube range, mocap time 0 = clip start
    assert(YoutubeClockSync.targetTime(yant, 0.0, yant.durationSec) == yant.startSec)
    assert(math.abs(YoutubeClockSync.targetTime(yant, 3.0, yant.durationSec) - (yant.startSec + 3.0)) < 1e-9)
    assert(YoutubeClockSync.targetTime(yant, 999.0, yant.durationSec) == yant.endSec)
  }

  test("drift correction seeks only beyond the threshold and respects the cooldown while playing") {
    assert(!YoutubeClockSync.needsSeek(10.2, 10.0, immediate = false, secondsSinceLastSeek = 5.0))
    assert(YoutubeClockSync.needsSeek(10.5, 10.0, immediate = false, secondsSinceLastSeek = 5.0))
    assert(!YoutubeClockSync.needsSeek(10.5, 10.0, immediate = false, secondsSinceLastSeek = 0.3))
    assert(YoutubeClockSync.needsSeek(9.5, 10.0, immediate = false, secondsSinceLastSeek = Double.PositiveInfinity))
    // paused / scrubbing / loop seam: correct at once
    assert(YoutubeClockSync.needsSeek(10.2, 10.0, immediate = true, secondsSinceLastSeek = 0.0))
    assert(!YoutubeClockSync.needsSeek(10.02, 10.0, immediate = true, secondsSinceLastSeek = 0.0))
    assert(!YoutubeClockSync.needsSeek(Double.NaN, 10.0, immediate = true, secondsSinceLastSeek = 9.0))
  }

  test("playback rate picks the closest supported YouTube rate") {
    assert(YoutubeClockSync.closestRate(1.0) == 1.0)
    assert(YoutubeClockSync.closestRate(0.72) == 0.75)
    assert(YoutubeClockSync.closestRate(0.5) == 0.5)
    assert(YoutubeClockSync.closestRate(1.3) == 1.25)
    assert(YoutubeClockSync.closestRate(0.1) == 0.25)
    assert(YoutubeClockSync.closestRate(Double.NaN) == 1.0)
    assert(math.abs(YoutubeClockSync.speedFactor(96.0, 192.0) - 0.5) < 1e-9)
  }
