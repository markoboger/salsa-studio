package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class YoutubeTrainingClipsSpec extends AnyFunSuite:
  import YoutubeTrainingClips.*

  private val yant = All.filter(_.videoId == "K9jNJCZ420E")
  private val jose = All.filter(_.videoId == "ekuRErhF_l4")

  test("catalog completeness: 30 Yant y Polina clips + 54 jose lunares 2 clips") {
    assert(yant.size == 30)
    assert(jose.size == 54)
    assert(All.size == 84)
    assert(yant.forall(_.author == YantYPolina))
    assert(jose.forall(_.author == JoseLunares))
    assert(yant.map(_.index) == (1 to 30).toVector)
    assert(jose.map(_.index) == (1 to 54).toVector)
    assert(All.map(_.id).distinct.size == All.size)
    assert(Authors == Vector(YantYPolina, JoseLunares))
  }

  test("every clip has startSec < endSec, a non-empty label and slug, and clips of a video are in time order") {
    All.foreach { c =>
      assert(c.startSec >= 0.0, c.id)
      assert(c.startSec < c.endSec, c.id)
      assert(c.durationSec > 0.0, c.id)
      assert(c.onScreenLabel.trim.nonEmpty, c.id)
      assert(c.slug.trim.nonEmpty, c.id)
    }
    for clips <- Seq(yant, jose) do
      clips.sliding(2).foreach { p => if p.size == 2 then assert(p(0).endSec <= p(1).startSec, p(0).id) }
  }

  test("exact manifest times and labels of the first and last clips") {
    assert(yant.head.startSec == 18.5 && yant.head.endSec == 26.6 && yant.head.onScreenLabel == "Bàsico (cerrado)")
    assert(yant.last.startSec == 875.8 && yant.last.endSec == 931.5 && yant.last.onScreenLabel == "Bayamo")
    assert(jose.head.startSec == 14.4 && jose.head.endSec == 27.0 && jose.head.category.contains("Familia del 70"))
    assert(jose(1).startSec == 28.15)
    assert(jose.last.startSec == 942.5 && jose.last.endSec == 968.0 && jose.last.onScreenLabel == "Zambuca")
    assert(yant.forall(_.category.isEmpty))
    assert(jose.forall(_.category.exists(_.nonEmpty)))
  }

  test("valid YouTube ids and timestamp links") {
    val idOk = "^[A-Za-z0-9_-]{11}$".r
    All.foreach { c =>
      assert(idOk.matches(c.videoId), c.id)
      assert(c.youtubeUrl == s"https://youtu.be/${c.videoId}?t=${math.floor(c.startSec).toInt}", c.id)
      assert(c.id.startsWith(MenuPrefix))
    }
    assert(yant.head.youtubeUrl == "https://youtu.be/K9jNJCZ420E?t=18")
    assert(jose.head.youtubeUrl == "https://youtu.be/ekuRErhF_l4?t=14")
  }

  test("menu values parse back to their clip; Library of Dance labels do not") {
    All.foreach(c => assert(parse(c.id).contains(c)))
    CaptureTake.values.foreach(t => assert(parse(t.label).isEmpty))
    assert(parse("yt:unknown:01").isEmpty)
    assert(parse("").isEmpty)
  }

  test("author filtering of the YouTube clips") {
    assert(forAuthor(Some(YantYPolina)).size == 30)
    assert(forAuthor(Some(JoseLunares)).size == 54)
    assert(forAuthor(Some(LibraryOfDance)).isEmpty)
    assert(forAuthor(None).size == 84)
    assert(forAuthor(Some("")).size == 84)
  }

  test("Figure menu groups: Library of Dance, Yant y Polina (Poly Na), jose lunares 2, All") {
    val lib = menuGroups(Some(LibraryOfDance))
    assert(lib.map(_.author) == Vector(LibraryOfDance))
    assert(lib.head.takes == CaptureTake.values.toVector)
    assert(lib.head.takes.size == 6)
    assert(lib.head.clips.isEmpty)

    val y = menuGroups(Some(YantYPolina))
    assert(y.map(_.author) == Vector(YantYPolina))
    assert(y.head.clips.size == 30 && y.head.takes.isEmpty)

    val j = menuGroups(Some(JoseLunares))
    assert(j.map(_.author) == Vector(JoseLunares))
    assert(j.head.clips.size == 54 && j.head.takes.isEmpty)

    for all <- Seq(None, Some(""), Some("All authors")) do
      val g = menuGroups(all)
      assert(g.map(_.author) == Vector(LibraryOfDance, YantYPolina, JoseLunares), all.toString)
      assert(g.map(x => x.takes.size + x.clips.size) == Vector(6, 30, 54), all.toString)
    assert(menuGroups(Some("nobody")).isEmpty)
    assert(MenuAuthors == Vector(LibraryOfDance, YantYPolina, JoseLunares))
    assert(CaptureTake.TrainingAuthors == MenuAuthors)
  }

  test("loop: needsLoop at/after endSec") {
    val c = jose.head // 14.4 .. 27.0
    assert(!YoutubeClipLoop.needsLoop(14.4, c))
    assert(!YoutubeClipLoop.needsLoop(20.0, c))
    assert(!YoutubeClipLoop.needsLoop(26.8, c))
    assert(YoutubeClipLoop.needsLoop(27.0, c))
    assert(YoutubeClipLoop.needsLoop(27.5, c))
    assert(YoutubeClipLoop.needsLoop(0.0, c))
    assert(YoutubeClipLoop.needsLoop(Double.NaN, c))
  }

  test("loop: wrap sends times outside [startSec, endSec) back to startSec, keeps inside times") {
    All.foreach { c =>
      assert(YoutubeClipLoop.wrap(c.endSec, c) == c.startSec, c.id)
      assert(YoutubeClipLoop.wrap(c.endSec + 5, c) == c.startSec, c.id)
      assert(YoutubeClipLoop.wrap(c.startSec - 0.5, c) == c.startSec, c.id)
      val mid = (c.startSec + c.endSec) / 2
      assert(YoutubeClipLoop.wrap(mid, c) == mid, c.id)
      assert(YoutubeClipLoop.wrap(c.startSec, c) == c.startSec, c.id)
    }
    val c = yant.head
    assert(YoutubeClipLoop.wrap(Double.NaN, c) == c.startSec)
    assert(YoutubeClipLoop.clamp(0.0, c) == c.startSec)
    assert(YoutubeClipLoop.clamp(100.0, c) == c.endSec)
    assert(YoutubeClipLoop.clamp(20.0, c) == 20.0)
    assert(YoutubeClipLoop.progress(c.startSec, c) == 0.0)
    assert(YoutubeClipLoop.progress(c.endSec, c) == 1.0)
    assert(math.abs(YoutubeClipLoop.progress((c.startSec + c.endSec) / 2, c) - 0.5) < 1e-9)
  }

  test("figure repeat: the beat jumps back at the loop seam") {
    assert(YoutubeClipLoop.figureRepeated(31.9, 0.0))
    assert(YoutubeClipLoop.figureRepeated(8.0, 7.5))
    assert(!YoutubeClipLoop.figureRepeated(3.0, 3.1))
    assert(!YoutubeClipLoop.figureRepeated(3.0, 3.0))
    assert(!YoutubeClipLoop.figureRepeated(Double.NaN, 0.0))
  }

  test("clipStem and gvhmrClothedAsset match ORICO clip filenames") {
    assert(yant.head.clipStem == "01_BasicStep_closed")
    assert(yant.head.gvhmrClothedAsset == "mocap/training/K9jNJCZ420E/01_BasicStep_closed_gvhmr_smplx_clothed.glb")
    assert(jose.head.clipStem == "01_Setenta")
    assert(jose.head.gvhmrClothedAsset == "mocap/training/ekuRErhF_l4/01_Setenta_gvhmr_smplx_clothed.glb")
  }

  test("TrainingMocapIndex.decode parses valid entries and ignores malformed/empty JSON") {
    assert(TrainingMocapIndex.decode("").isEmpty)
    assert(TrainingMocapIndex.decode("{}").isEmpty)
    assert(TrainingMocapIndex.decode("not json").isEmpty)
    val sample =
      """{
        |  "version": 1,
        |  "clips": {
        |    "yt:K9jNJCZ420E:01": {
        |      "asset": "mocap/training/K9jNJCZ420E/01_BasicStep_closed_gvhmr_smplx_clothed.glb",
        |      "durationSeconds": 8.0333,
        |      "fps": 30.0
        |    },
        |    "yt:ekuRErhF_l4:01": {
        |      "asset": "mocap/training/ekuRErhF_l4/01_Setenta_gvhmr_smplx_clothed.glb",
        |      "durationSeconds": 12.5667
        |    }
        |  }
        |}""".stripMargin
    val decoded = TrainingMocapIndex.decode(sample)
    assert(decoded.size == 2)
    assert(decoded("yt:K9jNJCZ420E:01").asset == yant.head.gvhmrClothedAsset)
    assert(math.abs(decoded("yt:K9jNJCZ420E:01").durationSeconds - 8.0333) < 1e-6)
    assert(decoded("yt:K9jNJCZ420E:01").fps == 30.0)
    assert(decoded("yt:ekuRErhF_l4:01").fps == 30.0)
  }

  test("TrainingMocapIndex.toCapturedFigure binds full clip duration safely including short clips") {
    val base = salsa.dsl.Figure("TestBasic", Vector(salsa.dsl.Segment(salsa.dsl.Position.Closed, salsa.dsl.Holds.Empty, Vector.fill(8)(salsa.dsl.Pause))))
    val entry = TrainingMocapEntry(yant.head.id, yant.head.gvhmrClothedAsset, 8.0333, 30.0)
    val cf = TrainingMocapIndex.toCapturedFigure(yant.head, entry, base)
    assert(cf.clip.asset == yant.head.gvhmrClothedAsset)
    assert(cf.clip.durationSeconds == 8.0333)
    assert(cf.controls.loop)
    assert(cf.playedCounts.first == 1 && cf.playedCounts.last == 24)
    assert(cf.clipTimeAt(0.0) == 0.0)
    assert(cf.clipTimeAt(23.0) < entry.durationSeconds)

    val shortEntry = TrainingMocapEntry(yant.head.id, yant.head.gvhmrClothedAsset, 1.6, 30.0)
    val cfShort = TrainingMocapIndex.toCapturedFigure(yant.head, shortEntry, base)
    assert(cfShort.playedCounts == salsa.dsl.CountRange(1, 8))
    assert(cfShort.clipTimeAt(7.0) < 1.6)
  }
