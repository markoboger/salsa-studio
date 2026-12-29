package salsa.engine

import org.scalatest.BeforeAndAfterEach
import org.scalatest.funsuite.AnyFunSuite

class ExtraTrainingClipsSpec extends AnyFunSuite with BeforeAndAfterEach:
  override protected def afterEach(): Unit =
    YoutubeTrainingClips.registerExtraClips(Vector.empty)
    super.afterEach()

  private def entry(id: String, batch: String, dur: Double = 20.0): (String, TrainingMocapEntry) =
    val dir = if batch == "dance_dojo_on1" then "dance_dojo_on1" else if batch == "library_of_dance_more" then "library_of_dance_more" else "K9jNJCZ420E"
    id -> TrainingMocapEntry(id, s"mocap/training_prompthmr/" + dir + "/x_prompthmr_smplx_clothed.glb", dur, 29.97)

  private val index = Map(
    entry("yt:K9jNJCZ420E:01", "training_84"),
    entry("yt:dance_dojo_on1:01", "dance_dojo_on1", 21.7884),
    entry("yt:dance_dojo_on1:04", "dance_dojo_on1", 23.0897),
    entry("yt:library_of_dance_more:tin", "library_of_dance_more", 12.0)
  )

  test("the catalog knows all 85 Dance Dojo clips and all 80 further Library of Dance clips") {
    assert(ExtraTrainingClips.Catalog.count(_.id.startsWith(ExtraTrainingClips.DanceDojoPrefix)) == 85)
    assert(ExtraTrainingClips.Catalog.count(_.id.startsWith(ExtraTrainingClips.LibraryOfDancePrefix)) == 80)
    assert(ExtraTrainingClips.Catalog.map(_.id).distinct.size == ExtraTrainingClips.Catalog.size)
    val dd1 = ExtraTrainingClips.metaOf("yt:dance_dojo_on1:01").get
    assert(dd1.videoId == "FjuphdzCM48")
    assert(dd1.author == "Dance Dojo")
    assert(dd1.label == "Basic Salsa Steps for Beginners On1 - Side Basic & Front-Back Basic")
    assert(ExtraTrainingClips.metaOf("yt:library_of_dance_more:ats").exists(m => m.author == "Library of Dance" && m.label == "Arch Turn Free Spin"))
    assert(ExtraTrainingClips.Catalog.forall(!_.label.contains("TheDanceDojo.com")))
  }

  test("only finished extra clips (present in the PromptHMR index) are registered, training_84 entries are ignored") {
    assert(YoutubeTrainingClips.Extra.isEmpty)
    assert(ExtraTrainingClips.registerFromIndex(index))
    assert(YoutubeTrainingClips.Extra.map(_.id) == Vector("yt:dance_dojo_on1:01", "yt:dance_dojo_on1:04", "yt:library_of_dance_more:tin"))
    assert(!ExtraTrainingClips.registerFromIndex(index)) // unchanged
    // a newly converted clip appears after the next load of the index
    val grown = index + entry("yt:dance_dojo_on1:02", "dance_dojo_on1")
    assert(ExtraTrainingClips.registerFromIndex(grown))
    assert(YoutubeTrainingClips.Extra.map(_.id).contains("yt:dance_dojo_on1:02"))
    assert(YoutubeTrainingClips.catalog.size == 84 + 4)
  }

  test("registered Dance Dojo clips carry their own YouTube video, author and clean label, looping from 0") {
    ExtraTrainingClips.registerFromIndex(index)
    val c = YoutubeTrainingClips.parse("yt:dance_dojo_on1:01").get
    assert(c.videoId == "FjuphdzCM48")
    assert(c.author == "Dance Dojo")
    assert(c.startSec == 0.0)
    assert(math.abs(c.endSec - 21.7884) < 1e-6)
    assert(c.youtubeUrl == "https://youtu.be/FjuphdzCM48?t=0")
    assert(c.menuLabel == "Basic Salsa Steps for Beginners On1 - Side Basic & Front-Back Basic")
    val l = YoutubeTrainingClips.parse("yt:library_of_dance_more:tin").get
    assert(l.author == "Library of Dance" && l.videoId == "NDDjJjTXjLM")
  }

  test("the Figure menu groups list Dance Dojo and Library of Dance extra clips under their authors") {
    ExtraTrainingClips.registerFromIndex(index)
    assert(YoutubeTrainingClips.MenuAuthors.contains("Dance Dojo"))
    val groups = YoutubeTrainingClips.menuGroups(None)
    val dd = groups.find(_.author == "Dance Dojo").get
    assert(dd.clips.map(_.id) == Vector("yt:dance_dojo_on1:01", "yt:dance_dojo_on1:04"))
    val lod = groups.find(_.author == "Library of Dance").get
    assert(lod.clips.map(_.id) == Vector("yt:library_of_dance_more:tin"))
    assert(lod.takes.nonEmpty)
    assert(YoutubeTrainingClips.menuGroups(Some("Dance Dojo")).map(_.author) == Vector("Dance Dojo"))
    // the existing training authors are unchanged
    assert(groups.find(_.author == YoutubeTrainingClips.YantYPolina).get.clips.size == 30)
    assert(groups.find(_.author == YoutubeTrainingClips.JoseLunares).get.clips.size == 54)
  }

  test("the bar filters offer Dance Dojo as author and its figures, consistently with the other videos") {
    import StudioBarVideoFilter.*
    val before = Videos.size
    ExtraTrainingClips.registerFromIndex(index)
    assert(Videos.size == before + 3)
    val dd = videoOf("yt:dance_dojo_on1:04").get
    assert(dd.author == "Dance Dojo")
    assert(dd.positions == Vector(Open))
    assert(barFigureOptions(Some(Open), None).exists(_._1 == dd.figureKey))
    assert(barAuthorOptions(Some(Open), None, Some(dd.figureKey)).contains("Dance Dojo"))
    assert(barResolve(Some(Open), None, Some(dd.figureKey), Some("Dance Dojo")).map(_.menuValue).contains("yt:dance_dojo_on1:04"))
    assert(selectionFor("yt:dance_dojo_on1:04").flatMap(_.author).contains("Dance Dojo"))
    assert(Videos.map(_.author).distinct.toSet == YoutubeTrainingClips.MenuAuthors.toSet)
  }

  test("extra clips without a GVHMR GLB fall back to their PromptHMR GLB under every body model") {
    val gvhmr = Map("yt:K9jNJCZ420E:01" -> TrainingMocapEntry("yt:K9jNJCZ420E:01", "mocap/training/K9jNJCZ420E/01_gvhmr_smplx_clothed.glb", 8.0))
    for m <- Seq(BodyModel.FlowHmrClothedCapture, BodyModel.SmplxClothed, BodyModel.Mannequin, BodyModel.PromptHmrClothedCapture) do
      assert(PromptHmrTrainingIndex.entryFor("yt:dance_dojo_on1:01", m, gvhmr, index).exists(_.asset.contains("dance_dojo_on1")), m.toString)
      assert(PromptHmrTrainingIndex.sourceLabel(m, "yt:dance_dojo_on1:01", gvhmr) == "PromptHMR (Clothed, Capture)", m.toString)
    assert(PromptHmrTrainingIndex.entryFor("yt:dance_dojo_on1:09", BodyModel.FlowHmrClothedCapture, gvhmr, index).isEmpty)
    // training_84 keeps the Body toggle
    assert(PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:01", BodyModel.FlowHmrClothedCapture, gvhmr, index).exists(_.asset.contains("_gvhmr_")))
    assert(PromptHmrTrainingIndex.entryFor("yt:K9jNJCZ420E:01", BodyModel.PromptHmrClothedCapture, gvhmr, index).exists(_.asset.contains("_prompthmr_")))
    assert(PromptHmrTrainingIndex.sourceLabel(BodyModel.FlowHmrClothedCapture, "yt:K9jNJCZ420E:01", gvhmr) == "GVHMR (Clothed, Capture)")
  }

  test("the catalog knows all 46 Salsaventura clips and registers them with author Salsaventura and YouTube startSec") {
    val svMeta = ExtraTrainingClips.Catalog.filter(_.id.startsWith(ExtraTrainingClips.SalsaventuraPrefix))
    assert(svMeta.size == 46)
    assert(svMeta.forall(_.author == ExtraTrainingClips.Salsaventura))
    assert(ExtraTrainingClips.isExtraClipId("yt:salsaventura:01"))
    val svIdx = Map(
      "yt:salsaventura:01" -> TrainingMocapEntry(
        "yt:salsaventura:01",
        "mocap/training_prompthmr/salsaventura/01_wV8cDpJa2f4_Salsa_Beginners_1_Salsa_Basic_Step_for_the_Absol_prompthmr_smplx_clothed.glb",
        44.96, 25.0, Some(187.0), Some(232.0)
      )
    )
    assert(ExtraTrainingClips.registerFromIndex(svIdx))
    val c = YoutubeTrainingClips.parse("yt:salsaventura:01").get
    assert(c.author == "Salsaventura")
    assert(c.videoId == "wV8cDpJa2f4")
    assert(c.startSec == 187.0)
    assert(c.youtubeUrl == "https://youtu.be/wV8cDpJa2f4?t=187")
    assert(YoutubeTrainingClips.MenuAuthors.contains("Salsaventura"))
  }
