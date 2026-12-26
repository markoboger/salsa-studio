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

  test("clip_tags.json decodes: 5 facets, 56 tags, 247 tagged entries") {
    assert(tagCatalog.facets == TagFacet.values.toVector)
    assert(tagCatalog.tags.size == 56)
    assert(tagCatalog.entries.size == 247)
    assert(tagCatalog.aliases.nonEmpty)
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

  test("dynamic total: 237 PromptHMR clips + 6 Library of Dance takes + 4 DSL figures = 247") {
    assert(catalog.size == 247)
    assert(catalog.count(_.kind == "youtube") == 237)
    assert(catalog.count(_.kind == "built-in-take") == 6)
    assert(catalog.count(_.kind == "built-in-dsl") == 4)
    assert(catalog.map(_.clipId).distinct.size == 247)
    assert(catalog.forall(_.tagIds.nonEmpty), catalog.filter(_.tagIds.isEmpty).map(_.clipId).mkString(", "))
  }

  test("menu values and catalog ids map both ways") {
    catalog.foreach(e => assert(ClipTags.clipIdOfMenuValue(e.menuValue) == e.clipId || e.kind == "built-in-dsl", e.clipId))
    assert(ClipTags.menuValueOfClipId("take:crossbody-lead") == "Crossbody Lead")
    assert(ClipTags.clipIdOfMenuValue("BasicStep") == "take:basic")
    assert(ClipTags.menuValueOfClipId("dsl:guapea") == "guapea")
  }

  test("Author dropdown counts are computed from the catalog and sum to 247") {
    val counts = ClipTags.authorCounts(catalog)
    assert(counts.map(_._2).sum == catalog.size)
    assert(counts.map(_._1).toSet == catalog.map(_.author).toSet)
    assert(counts.toMap.get(ClipTags.StudioAuthor).contains(4))
  }

  test("Position dropdown counts count every entry once and sum to 247") {
    assert(Position_values.sum == 247)
  }

  private def Position_values: Vector[Int] =
    salsa.dsl.Position.values.toVector.map(p => ClipTags.positionCount(catalog, p.toString))

  test("Handholds counts (no position chosen) count every entry once and sum to 247") {
    val holds = catalog.flatMap(_.primaryHandhold).distinct
    assert(holds.map(ClipTags.handholdCount(catalog, _)).sum == 247)
  }

  test("Figure counts over all video figures plus the DSL figures sum to 247") {
    val keys = catalog.map(_.figureKey).distinct
    assert(keys.map(ClipTags.figureCount(catalog, _)).sum == 247)
  }

  test("adding a new catalog entry updates every count automatically") {
    val newClip = StudioVideo("yt:new_source:01", "slug:sombrero_new", "Sombrero Nuevo", "New Author",
      Vector(StudioBarVideoFilter.Open), Vector("LeftRight"))
    val grown = ClipTags.catalog(tagCatalog, videos :+ newClip, dsl)
    assert(ClipTags.total(grown) == 248)
    assert(ClipTags.authorCounts(grown).map(_._2).sum == 248)
    assert(ClipTags.authorCount(grown, "New Author") == 1)
    assert(salsa.dsl.Position.values.toVector.map(p => ClipTags.positionCount(grown, p.toString)).sum == 248)
    assert(ClipTags.positionCount(grown, "Open") == ClipTags.positionCount(catalog, "Open") + 1)
    assert(ClipTags.figureCount(grown, "slug:sombrero_new") == 1)
    val grownDsl = ClipTags.catalog(tagCatalog, videos, dsl :+ "newFigure")
    assert(ClipTags.total(grownDsl) == 248)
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

  test("live facet counts: unfiltered, Style and Level cover all 247 entries") {
    assert(ClipTags.facetCount(catalog, TagFilter(), tagCatalog, TagFacet.Style) == 247)
    assert(ClipTags.facetCount(catalog, TagFilter(), tagCatalog, TagFacet.Level) == 247)
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    val f = TagFilter(Set(cuban))
    assert(ClipTags.facetCount(catalog, f, tagCatalog, TagFacet.Level) == catalog.count(_.tagIds.contains(cuban)))
  }

  test("dropdown counts follow the tag filter and still partition the filtered catalog") {
    val cuban = tagCatalog.tags.find(_.label == "Cuban").get.id
    val filtered = ClipTags.filter(catalog, TagFilter(Set(cuban)), tagCatalog)
    assert(filtered.size < 247)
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
