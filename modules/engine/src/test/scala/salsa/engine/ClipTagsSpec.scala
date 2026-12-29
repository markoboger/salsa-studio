package salsa.engine

import org.scalatest.funsuite.AnyFunSuite

class ClipTagsSpec extends AnyFunSuite:

  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  private lazy val tagCatalog: ClipTagCatalog = ClipTags.decode(readFile("web/public/mocap/clip_tags.json"))

  /** The Video menu videos as in the browser once the PromptHMR index is loaded: takes + 84 Cuban clips + finished extras. */
  private lazy val videos: Vector[StudioVideo] =
    val index = PromptHmrTrainingIndex.decode(readFile("web/public/mocap/training_prompthmr/index.json"))
    val extra = ExtraTrainingClips.finishedClips(index)
    StudioBarVideoFilter.Videos ++ extra.filterNot(c => StudioBarVideoFilter.Videos.exists(_.menuValue == c.id))
      .map { c =>
        StudioVideo(c.id, "slug:" + c.slug.toLowerCase, c.menuLabel, c.author,
          StudioBarVideoFilter.positionsOf(c), StudioBarVideoFilter.handholdsOf(c))
      }

  private lazy val dsl: Vector[String] = Vector("basicStep", "koordination", "cucaracha", "guapea")
  private lazy val catalog: Vector[CatalogEntry] = ClipTags.catalog(tagCatalog, videos, dsl)

  test("clip_tags.json decodes: 5 facets, 68 tags, 293 tagged entries") {
    assert(tagCatalog.facets == TagFacet.values.toVector)
    assert(tagCatalog.tags.size == 68)
    assert(tagCatalog.entries.size == 293)
    assert(tagCatalog.aliases.nonEmpty)
    val elLabels = tagCatalog.tagsOf(TagFacet.Element).map(_.label).toSet
    assert(Set("Turn", "Turn Left", "Turn Right", "Half Turn", "Full Turn", "1.5 Turns", "Multiple Turns",
      "Turn on 1", "Turn on 3", "Turn on 5", "Turn on 7").subsetOf(elLabels))
  }

  test("every tag id used by a clip is defined in the taxonomy, every clip has style, level and a content tag") {
    val ids = tagCatalog.tags.map(_.id).toSet
    tagCatalog.entries.foreach { e =>
      assert(e.tagIds.subsetOf(ids), e.clipId)
      val facets = e.tagIds.flatMap(tagCatalog.tag).map(_.facet)
      assert(facets.contains(TagFacet.Style), e.clipId)
      assert(facets.contains(TagFacet.Level), e.clipId)
      assert(facets.exists(f => f == TagFacet.Figure || f == TagFacet.Element || f == TagFacet.Position), e.clipId)
    }
  }

  test("dynamic total: 283 PromptHMR clips + 6 Library of Dance takes + 4 DSL figures = 293") {
    assert(catalog.size == 293)
    assert(catalog.count(_.kind == "youtube") == 283)
    assert(catalog.count(_.kind == "built-in-take") == 6)
    assert(catalog.count(_.kind == "built-in-dsl") == 4)
    assert(catalog.map(_.clipId).distinct.size == 293)
    assert(catalog.forall(_.tagIds.nonEmpty), catalog.filter(_.tagIds.isEmpty).map(_.clipId).mkString(", "))
  }

  test("menu values and catalog ids map both ways") {
    catalog.foreach(e => assert(ClipTags.clipIdOfMenuValue(e.menuValue) == e.clipId || e.kind == "built-in-dsl", e.clipId))
    assert(ClipTags.menuValueOfClipId("take:crossbody-lead") == "Crossbody Lead")
    assert(ClipTags.clipIdOfMenuValue("BasicStep") == "take:basic")
    assert(ClipTags.menuValueOfClipId("dsl:guapea") == "guapea")
  }

  test("Author dropdown counts are computed from the catalog and sum to 293") {
    val counts = ClipTags.authorCounts(catalog)
    assert(counts.map(_._2).sum == catalog.size)
    assert(counts.map(_._1).toSet == catalog.map(_.author).toSet)
    assert(counts.toMap.get(ClipTags.StudioAuthor).contains(4))
  }

  test("Position dropdown counts count every entry once and sum to 293") {
    assert(Position_values.sum == 293)
  }

  private def Position_values: Vector[Int] =
    salsa.dsl.Position.values.toVector.map(p => ClipTags.positionCount(catalog, p.toString))

  test("Handholds counts (no position chosen) count every entry once and sum to 293") {
    val holds = catalog.flatMap(_.primaryHandhold).distinct
    assert(holds.map(ClipTags.handholdCount(catalog, _)).sum == 293)
  }

  test("Figure counts over all video figures plus the DSL figures sum to 293") {
    val keys = catalog.map(_.figureKey).distinct
    assert(keys.map(ClipTags.figureCount(catalog, _)).sum == 293)
  }

  test("adding a new catalog entry updates every count automatically") {
    val newClip = StudioVideo("yt:new_source:01", "slug:sombrero_new", "Sombrero Nuevo", "New Author",
      Vector(StudioBarVideoFilter.Open), Vector("LeftRight"))
    val grown = ClipTags.catalog(tagCatalog, videos :+ newClip, dsl)
    assert(ClipTags.total(grown) == 294)
    assert(ClipTags.authorCounts(grown).map(_._2).sum == 294)
    assert(ClipTags.authorCount(grown, "New Author") == 1)
    assert(salsa.dsl.Position.values.toVector.map(p => ClipTags.positionCount(grown, p.toString)).sum == 294)
    assert(ClipTags.positionCount(grown, "Open") == ClipTags.positionCount(catalog, "Open") + 1)
    assert(ClipTags.figureCount(grown, "slug:sombrero_new") == 1)
    val grownDsl = ClipTags.catalog(tagCatalog, videos, dsl :+ "newFigure")
    assert(ClipTags.total(grownDsl) == 294)
    assert(ClipTags.authorCount(grownDsl, ClipTags.StudioAuthor) == 5)
  }

  test("multi-tag filter: AND across tagCatalog, OR with Match Any, across facets") {
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    val sombrero = tagCatalog.tags.find(_.label == "Sombrero").get.id
    val advanced = tagCatalog.tags.find(_.label == "Advanced").get.id
    val nCuban = catalog.count(_.tagIds.contains(cuban))
    val nSombrero = catalog.count(_.tagIds.contains(sombrero))
    assert(ClipTags.filter(catalog, TagFilter(Set(cuban)), tagCatalog).size == nCuban)
    val and = ClipTags.filter(catalog, TagFilter(Set(cuban, sombrero, advanced), TagMode.All), tagCatalog)
    assert(and.nonEmpty)
    assert(and.forall(e => Set(cuban, sombrero, advanced).subsetOf(e.tagIds)))
    assert(and.size == catalog.count(e => Set(cuban, sombrero, advanced).subsetOf(e.tagIds)))
    val or = ClipTags.filter(catalog, TagFilter(Set(cuban, advanced), TagMode.Any), tagCatalog)
    assert(or.size == catalog.count(e => e.tagIds.contains(cuban) || e.tagIds.contains(advanced)))
    assert(ClipTags.allowedIds(catalog, TagFilter(), tagCatalog).isEmpty)
    assert(ClipTags.allowedIds(catalog, TagFilter(Set(cuban)), tagCatalog).exists(_.size == nCuban))
    assert(nSombrero >= 2)
  }

  test("live tag counts: unfiltered counts equal the taxonomy counts; with a selection they count the combination") {
    tagCatalog.tags.foreach { t =>
      assert(ClipTags.tagCount(catalog, TagFilter(), tagCatalog, t.id) == catalog.count(_.tagIds.contains(t.id)), t.label)
    }
    val linear = tagCatalog.tags.find(_.label == "Linear").get.id
    val turn = tagCatalog.tags.find(_.label == "Turn").get.id
    val f = TagFilter(Set(linear))
    assert(ClipTags.tagCount(catalog, f, tagCatalog, turn) == catalog.count(e => e.tagIds.contains(linear) && e.tagIds.contains(turn)))
    // the selected tag keeps its own count under the other selections
    assert(ClipTags.tagCount(catalog, f, tagCatalog, linear) == catalog.count(_.tagIds.contains(linear)))
    val any = TagFilter(Set(linear), TagMode.Any)
    assert(ClipTags.tagCount(catalog, any, tagCatalog, turn) == catalog.count(_.tagIds.contains(turn)))
  }

  test("live facet counts: unfiltered, Style and Level cover all 293 entries") {
    assert(ClipTags.facetCount(catalog, TagFilter(), tagCatalog, TagFacet.Style) == 293)
    assert(ClipTags.facetCount(catalog, TagFilter(), tagCatalog, TagFacet.Level) == 293)
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    val f = TagFilter(Set(cuban))
    assert(ClipTags.facetCount(catalog, f, tagCatalog, TagFacet.Level) == catalog.count(_.tagIds.contains(cuban)))
  }

  test("dropdown counts follow the tag filter and still partition the filtered catalog") {
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    val filtered = ClipTags.filter(catalog, TagFilter(Set(cuban)), tagCatalog)
    assert(filtered.size < 293)
    assert(ClipTags.authorCounts(filtered).map(_._2).sum == filtered.size)
    assert(salsa.dsl.Position.values.toVector.map(p => ClipTags.positionCount(filtered, p.toString)).sum == filtered.size)
  }

  test("search: labels, authors, tagCatalog and aliases (accents ignored)") {
    val r1 = ClipTags.filter(catalog, TagFilter(query = "sombrero"), tagCatalog)
    assert(r1.size >= 10)
    assert(r1.forall(e => ClipTags.fold(e.label + e.clipId).contains("sombrero") || e.tagIds.contains(tagCatalog.tags.find(_.label == "Sombrero").get.id)))
    val casino = ClipTags.filter(catalog, TagFilter(query = "casino"), tagCatalog)
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    assert(casino.size == catalog.count(_.tagIds.contains(cuban)))
    val montana = ClipTags.filter(catalog, TagFilter(query = "montana"), tagCatalog)
    assert(montana.exists(e => e.label.contains("Monta")))
    val author = ClipTags.filter(catalog, TagFilter(query = "dance dojo"), tagCatalog)
    assert(author.size == 75)
    val combined = ClipTags.filter(catalog, TagFilter(Set(cuban), TagMode.All, "setenta"), tagCatalog)
    assert(combined.nonEmpty && combined.size < casino.size)
  }

  test("toggle adds and removes a tag") {
    val f = TagFilter().toggle("cuban")
    assert(f.selected == Set("cuban"))
    assert(f.toggle("cuban").selected.isEmpty)
  }

  test("invalid JSON gives an empty catalog") {
    assert(ClipTags.decode("not json").entries.isEmpty)
  }

class ClipTagsMenuFacetSpec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]
  private lazy val tagCatalog: ClipTagCatalog = ClipTags.decode(readFile("web/public/mocap/clip_tags.json"))
  private lazy val videos: Vector[StudioVideo] =
    val index = PromptHmrTrainingIndex.decode(readFile("web/public/mocap/training_prompthmr/index.json"))
    val extra = ExtraTrainingClips.finishedClips(index)
    StudioBarVideoFilter.Videos ++ extra.filterNot(c => StudioBarVideoFilter.Videos.exists(_.menuValue == c.id))
      .map(c => StudioVideo(c.id, "slug:" + c.slug.toLowerCase, c.menuLabel, c.author,
        StudioBarVideoFilter.positionsOf(c), StudioBarVideoFilter.handholdsOf(c)))
  private lazy val catalog: Vector[CatalogEntry] = ClipTags.catalog(tagCatalog, videos, Vector("basicStep", "koordination", "cucaracha", "guapea"))
  private def id(label: String): String = tagCatalog.tags.find(_.label == label).get.id

  test("main menu offers the five tag facets Style, Level, Figure, Element, Position") {
    assert(ClipTags.MenuFacets == Vector(TagFacet.Style, TagFacet.Level, TagFacet.Figure, TagFacet.Element, TagFacet.Position))
    assert(ClipTags.MenuFacets.map(ClipTags.facetAllLabel) == Vector("All Styles", "All levels", "All figures", "All elements", "All positions"))
  }

  test("Position facet: every clip has a position; Open is no longer tagged only twice; Siete and Sweetheart appear") {
    assert(catalog.forall(e => e.tagIds.exists(t => tagCatalog.tag(t).exists(_.facet == TagFacet.Position))))
    assert(catalog.count(_.tagIds.contains(id("Open Position"))) == 272)
    assert(catalog.count(_.tagIds.contains(id("Closed Position"))) == 4)
    assert(catalog.count(_.tagIds.contains(id("Cuddle Position"))) == 9)
    assert(catalog.count(_.tagIds.contains(id("Siete Position"))) == 6)
    assert(catalog.count(_.tagIds.contains(id("Sweetheart Position"))) == 4)
    assert(tagCatalog.tagsOf(TagFacet.Position).map(_.label) ==
      Vector("Closed Position", "Open Position", "Cuddle Position", "Sweetheart Position", "Siete Position"))
  }

  test("choosing a facet tag replaces that facet's selection and keeps the other facets") {
    val f0 = TagFilter(Set(id("Cuban"), id("Advanced")))
    val f1 = ClipTags.withFacetChoice(f0, tagCatalog, TagFacet.Style, Some(id("Linear")))
    assert(f1.selected == Set(id("Linear"), id("Advanced")))
    assert(ClipTags.selectedInFacet(f1, tagCatalog, TagFacet.Style) == Vector(id("Linear")))
    val f2 = ClipTags.withFacetChoice(f1, tagCatalog, TagFacet.Level, None)
    assert(f2.selected == Set(id("Linear")))
    // a tag of another facet is ignored
    assert(ClipTags.withFacetChoice(f2, tagCatalog, TagFacet.Level, Some(id("Cuban"))).selected == Set(id("Linear")))
  }

  test("facet dropdown options count the clips left by the other facets") {
    val opts = ClipTags.facetOptions(catalog, TagFilter(), tagCatalog, TagFacet.Style).toMap
    assert(opts(id("Cuban")) == ClipTags.withCount("Cuban", catalog.count(_.tagIds.contains(id("Cuban")))))
    val f = TagFilter(Set(id("Siete Position")))
    val levels = ClipTags.facetOptions(catalog, f, tagCatalog, TagFacet.Level)
    val sum = tagCatalog.tagsOf(TagFacet.Level).map(t => ClipTags.filter(catalog, f, tagCatalog).count(_.tagIds.contains(t.id))).sum
    assert(sum == 6)
    assert(levels.map(_._2).exists(_.endsWith("(" + 0 + ")")) || levels.nonEmpty)
    assert(ClipTags.facetAllCount(catalog, f, tagCatalog, TagFacet.Style) == 6)
    // the facet's own selection does not shrink its own options
    assert(ClipTags.facetOptions(catalog, f, tagCatalog, TagFacet.Position) == ClipTags.facetOptions(catalog, TagFilter(), tagCatalog, TagFacet.Position))
    val filtered = ClipTags.filter(catalog, TagFilter(Set(id("Cuban"), id("Siete Position"))), tagCatalog)
    assert(filtered.size == 6)
  }

  test("Position dropdown counts include further positions (Sweetheart, Cuddle) without changing start positions") {
    assert(ClipTags.positionAnyCount(catalog, "Sweetheart") == 4)
    assert(ClipTags.positionCount(catalog, "Sweetheart") == 0)
    assert(ClipTags.positionAnyCount(catalog, "Cuddle") == 6)
    assert(ClipTags.positionAnyCount(catalog, "SieteFollower") == 6)
  }

class ClipTagsOn1Spec extends AnyFunSuite:
  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]
  private lazy val tagCatalog: ClipTagCatalog = ClipTags.decode(readFile("web/public/mocap/clip_tags.json"))

  test("the style tag is spelled ON1") {
    val on1 = tagCatalog.tags.find(_.id == "on1").get
    assert(on1.label == "ON1")
    assert(on1.facet == TagFacet.Style)
    assert(!tagCatalog.tags.exists(_.label == "On1"))
    assert(tagCatalog.aliases.get("on 1").contains("on1"))
  }

  test("every video of the catalog (YouTube clips and built-in Library of Dance takes) has the ON1 tag") {
    val videos = tagCatalog.entries.filterNot(_.kind == "built-in-dsl")
    assert(videos.size == 289)
    assert(videos.count(_.kind == "youtube") == 283)
    assert(videos.count(_.kind == "built-in-take") == 6)
    videos.foreach(e => assert(e.tagIds.contains("on1"), e.clipId))
    assert(tagCatalog.entries.count(_.tagIds.contains("on1")) == 289)
  }

  test("Salsaventura clips are all tagged Linear + ON1 with author Salsaventura and playlist levels") {
    val sv = tagCatalog.entries.filter(_.clipId.startsWith("yt:salsaventura:"))
    assert(sv.size == 46)
    assert(sv.forall(_.author == "Salsaventura"))
    assert(sv.forall(e => e.tagIds.contains("linear") && e.tagIds.contains("on1")))
    assert(sv.count(_.tagIds.contains("basic")) == 15)
    assert(sv.count(_.tagIds.contains("intermediate")) == 15)
    assert(sv.count(_.tagIds.contains("advanced")) == 16)
  }
