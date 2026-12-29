package salsa.engine

import scala.scalajs.js

/** One facet of the clip tag taxonomy (Style, Level, Figure, Element, Position), in display order. */
enum TagFacet(val label: String):
  case Style    extends TagFacet("Style")
  case Level    extends TagFacet("Level")
  case Figure   extends TagFacet("Figure")
  case Element  extends TagFacet("Element")
  case Position extends TagFacet("Position")

object TagFacet:
  def parse(s: String): Option[TagFacet] = values.find(_.label.equalsIgnoreCase(s))

/** One tag of the taxonomy. */
final case class TagDef(id: String, label: String, facet: TagFacet, description: String)

/** The tags of one catalog entry (a PromptHMR training clip, a Library of Dance take or a DSL figure). */
final case class ClipTagEntry(
    clipId: String,
    kind: String,
    author: String,
    label: String,
    tagIds: Set[String]
)

/** How several selected tags combine: All = AND, Any = OR. */
enum TagMode:
  case All, Any

/** The tag selection and the search text of the Tags popover. */
final case class TagFilter(
    selected: Set[String] = Set.empty,
    mode: TagMode = TagMode.All,
    query: String = ""
):
  def isEmpty: Boolean = selected.isEmpty && query.trim.isEmpty
  def toggle(tagId: String): TagFilter =
    copy(selected = if selected.contains(tagId) then selected - tagId else selected + tagId)

/** The decoded /mocap/clip_tags.json. */
final case class ClipTagCatalog(
    facets: Vector[TagFacet],
    tags: Vector[TagDef],
    aliases: Map[String, String],
    entries: Vector[ClipTagEntry]
):
  private val tagById: Map[String, TagDef] = tags.map(t => t.id -> t).toMap
  def tag(id: String): Option[TagDef] = tagById.get(id)
  def tagsOf(f: TagFacet): Vector[TagDef] = tags.filter(_.facet == f)
  def entry(clipId: String): Option[ClipTagEntry] = entries.find(_.clipId == clipId)

object ClipTagCatalog:
  val empty: ClipTagCatalog = ClipTagCatalog(TagFacet.values.toVector, Vector.empty, Map.empty, Vector.empty)

/** One entry of the Salsa Studio catalog as counted and filtered by the top bar: every playable PromptHMR training
  * clip, the Library of Dance takes and the synthesized DSL figures (247 today). Built from the loaded data, so new
  * videos change every count automatically.
  */
final case class CatalogEntry(
    clipId: String,
    menuValue: String,
    label: String,
    author: String,
    kind: String,
    positions: Vector[String],
    handholds: Vector[String],
    figureKey: String,
    tagIds: Set[String]
):
  def primaryPosition: Option[String] = positions.headOption
  def primaryHandhold: Option[String] = handholds.headOption

object ClipTags:

  val Url: String = "mocap/clip_tags.json"

  val StudioAuthor: String = "Salsa Studio"

  /** Author display order; authors not listed follow alphabetically. */
  val AuthorOrder: Vector[String] =
    Vector("Library of Dance", "Dance Dojo", "Yant y Polina (Poly Na)", "jose lunares 2", StudioAuthor)

  // ----------------------------------------------------------------------------------------------------------------
  // ids

  /** Catalog id of a Library of Dance take. */
  def takeClipId(t: CaptureTake): String = "take:" + t.id

  /** Catalog id of a synthesized DSL figure. */
  def dslClipId(figureName: String): String =
    "dsl:" + (if figureName.equalsIgnoreCase("BasicStep") then "basicStep" else figureName)

  /** Catalog id of a Video menu value (YouTube clip id or Library of Dance take label). */
  def clipIdOfMenuValue(menuValue: String): String =
    CaptureTake.parse(menuValue).map(takeClipId).getOrElse(menuValue)

  /** Video menu value of a catalog id (take ids -> take label; DSL ids -> figure name; clip ids unchanged). */
  def menuValueOfClipId(clipId: String): String =
    if clipId.startsWith("take:") then
      val id = clipId.stripPrefix("take:")
      CaptureTake.values.find(_.id == id).map(_.label).getOrElse(clipId)
    else if clipId.startsWith("dsl:") then clipId.stripPrefix("dsl:")
    else clipId

  // ----------------------------------------------------------------------------------------------------------------
  // decoding

  private def str(d: js.Dynamic, k: String): Option[String] =
    val v = d.selectDynamic(k)
    if js.isUndefined(v) || v == null then None else Some(v.toString)

  private def arr(d: js.Dynamic, k: String): Vector[js.Dynamic] =
    val v = d.selectDynamic(k)
    if js.isUndefined(v) || v == null || !js.Array.isArray(v) then Vector.empty
    else v.asInstanceOf[js.Array[js.Dynamic]].toVector

  private def strArr(d: js.Dynamic, k: String): Vector[String] =
    val v = d.selectDynamic(k)
    if js.isUndefined(v) || v == null || !js.Array.isArray(v) then Vector.empty
    else v.asInstanceOf[js.Array[String]].toVector

  private def keys(d: js.Dynamic): Vector[String] =
    if js.isUndefined(d) || d == null then Vector.empty
    else js.Object.keys(d.asInstanceOf[js.Object]).toVector

  /** Parses clip_tags.json; invalid input gives an empty catalog. */
  def decode(json: String): ClipTagCatalog =
    try
      val root = js.JSON.parse(json)
      val tax = root.taxonomy
      val facets = TagFacet.values.toVector
      val tags = facets.flatMap { f =>
        arr(tax, f.label).flatMap { t =>
          for id <- str(t, "id"); label <- str(t, "tag")
          yield TagDef(id, label, f, str(t, "description").getOrElse(""))
        }
      }
      val aliasDyn = root.aliases
      val labelToId = tags.map(t => t.label -> t.id).toMap
      val aliases = keys(aliasDyn).flatMap { a =>
        str(aliasDyn, a).flatMap(target => labelToId.get(target).orElse(tags.find(_.id == target).map(_.id))).map(a -> _)
      }.toMap
      val clipsDyn = root.clips
      val entries = keys(clipsDyn).map { cid =>
        val c = clipsDyn.selectDynamic(cid)
        ClipTagEntry(
          clipId = cid,
          kind = str(c, "kind").getOrElse("youtube"),
          author = str(c, "author").getOrElse(""),
          label = str(c, "label").getOrElse(cid),
          tagIds = strArr(c, "tagIds").toSet
        )
      }
      ClipTagCatalog(facets, tags, aliases, entries)
    catch case _: Throwable => ClipTagCatalog.empty

  // ----------------------------------------------------------------------------------------------------------------
  // catalog

  /** Positions / hand hold of a synthesized DSL figure (Basic Step in Closed, the others in Open). */
  private def dslPlacement(name: String): (Vector[String], Vector[String]) =
    (Vector(StudioBarVideoFilter.Closed), Vector(StudioBarVideoFilter.NoneHold))

  /** The whole catalog: the Video menu videos (Library of Dance takes, the YouTube training clips and the finished
    * extra batches) plus the synthesized DSL figures, each with its tags from clip_tags.json (none if unknown).
    */
  def catalog(
      tags: ClipTagCatalog,
      videos: Vector[StudioVideo] = StudioBarVideoFilter.Videos,
      dslFigures: Vector[String] = Vector("basicStep", "koordination", "cucaracha", "guapea")
  ): Vector[CatalogEntry] =
    val videoEntries = videos.map { v =>
      val cid = clipIdOfMenuValue(v.menuValue)
      val e = tags.entry(cid)
      CatalogEntry(cid, v.menuValue, v.figureLabel, v.author, if cid.startsWith("take:") then "built-in-take" else "youtube",
        v.positions, v.handholds, v.figureKey, e.map(_.tagIds).getOrElse(Set.empty))
    }
    val dsl = dslFigures.map { name =>
      val cid = dslClipId(name)
      val (pos, hold) = dslPlacement(name)
      val tagEntry = tags.entry(cid).orElse(tags.entries.find(_.clipId.equalsIgnoreCase(cid)))
      CatalogEntry(cid, name, name, StudioAuthor, "built-in-dsl", pos, hold, cid, tagEntry.map(_.tagIds).getOrElse(Set.empty))
    }
    videoEntries ++ dsl

  // ----------------------------------------------------------------------------------------------------------------
  // filtering

  /** Lower case without diacritics. */
  def fold(s: String): String =
    Option(s).getOrElse("").toLowerCase.map(c => AccentFold.getOrElse(c, c))

  private val AccentFold: Map[Char, Char] =
    "áàâäãå".map(_ -> 'a').toMap ++ "éèêë".map(_ -> 'e') ++ "íìîï".map(_ -> 'i') ++
      "óòôöõ".map(_ -> 'o') ++ "úùûü".map(_ -> 'u') ++ Map('ñ' -> 'n', 'ç' -> 'c')

  private def tokens(q: String): Vector[String] =
    fold(q).split("\\s+").toVector.map(_.trim).filter(_.nonEmpty)

  private def tokenMatches(tok: String, e: CatalogEntry, tags: ClipTagCatalog): Boolean =
    val tagLabels = e.tagIds.toVector.flatMap(tags.tag).map(t => fold(t.label))
    fold(e.label).contains(tok) || fold(e.author).contains(tok) || fold(e.clipId).contains(tok) ||
      tagLabels.exists(_.contains(tok)) ||
      tags.aliases.exists((a, id) => fold(a).contains(tok) && e.tagIds.contains(id))

  def matches(e: CatalogEntry, f: TagFilter, tags: ClipTagCatalog): Boolean =
    val tagOk =
      if f.selected.isEmpty then true
      else f.mode match
        case TagMode.All => f.selected.subsetOf(e.tagIds)
        case TagMode.Any => f.selected.exists(e.tagIds.contains)
    tagOk && tokens(f.query).forall(tokenMatches(_, e, tags))

  def filter(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog): Vector[CatalogEntry] =
    if f.isEmpty then entries else entries.filter(matches(_, f, tags))

  /** Catalog ids passing the filter; None when the filter is empty (no restriction). */
  def allowedIds(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog): Option[Set[String]] =
    if f.isEmpty then None else Some(filter(entries, f, tags).map(_.clipId).toSet)

  /** Entries passing the filter, ignoring one tag (for the live count of that tag: how many entries would match if it
    * were added to the selection).
    */
  def tagCount(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog, tagId: String): Int =
    val base = f.mode match
      case TagMode.All => f.copy(selected = f.selected - tagId)
      case TagMode.Any => f.copy(selected = Set.empty)
    filter(entries, base, tags).count(_.tagIds.contains(tagId))

  /** Live count of a facet: entries passing the filter that carry at least one tag of the facet. */
  def facetCount(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog, facet: TagFacet): Int =
    val ids = tags.tagsOf(facet).map(_.id).toSet
    filter(entries, f, tags).count(_.tagIds.exists(ids.contains))

  // ----------------------------------------------------------------------------------------------------------------
  // dropdown counts (each entry counted once, so the options of a dropdown add up to the catalog)

  def total(entries: Vector[CatalogEntry]): Int = entries.size

  def orderedAuthors(entries: Vector[CatalogEntry]): Vector[String] =
    val found = entries.map(_.author).distinct
    AuthorOrder.filter(found.contains) ++ found.filterNot(AuthorOrder.contains).sorted

  /** Author counts over the whole catalog (Salsa Studio = the synthesized DSL figures). */
  def authorCounts(entries: Vector[CatalogEntry]): Vector[(String, Int)] =
    orderedAuthors(entries).map(a => a -> entries.count(_.author == a))

  /** Position counts: every entry once, in its primary position. */
  def positionCounts(entries: Vector[CatalogEntry]): Vector[(String, Int)] =
    entries.flatMap(_.primaryPosition).distinct.map(p => p -> entries.count(_.primaryPosition.contains(p)))

  def positionCount(entries: Vector[CatalogEntry], position: String): Int =
    entries.count(_.primaryPosition.contains(position))

  /** Position dropdown counts: every entry danced in that position, also when it is a further position of the clip
    * (e.g. Sweetheart after an Open start). An entry can count for several positions.
    */
  def positionAnyCount(entries: Vector[CatalogEntry], position: String): Int =
    entries.count(_.positions.contains(position))

  // ----------------------------------------------------------------------------------------------------------------
  // main menu facet dropdowns (Style, Level, Figure, Element, Position)

  /** The facets offered as dropdowns in the main menu, in display order. */
  val MenuFacets: Vector[TagFacet] = Vector(TagFacet.Style, TagFacet.Level, TagFacet.Figure, TagFacet.Element, TagFacet.Position)

  /** "All ..." label of a facet dropdown. */
  def facetAllLabel(f: TagFacet): String = f match
    case TagFacet.Style    => "All Styles"
    case TagFacet.Level    => "All levels"
    case TagFacet.Figure   => "All figures"
    case TagFacet.Element  => "All elements"
    case TagFacet.Position => "All positions"

  /** The tags of a facet selected in the filter. */
  def selectedInFacet(f: TagFilter, tags: ClipTagCatalog, facet: TagFacet): Vector[String] =
    tags.tagsOf(facet).map(_.id).filter(f.selected.contains)

  /** Chooses one tag of a facet in the main menu dropdown (None = "All"): replaces the facet's previous selection and
    * keeps the selections of the other facets.
    */
  def withFacetChoice(f: TagFilter, tags: ClipTagCatalog, facet: TagFacet, tagId: Option[String]): TagFilter =
    val facetIds = tags.tagsOf(facet).map(_.id).toSet
    val kept = f.selected -- facetIds
    f.copy(selected = tagId.filter(facetIds.contains).fold(kept)(kept + _))

  /** Entries passing the filter except the selection inside the given facet (the pool a facet dropdown counts over). */
  def withoutFacet(f: TagFilter, tags: ClipTagCatalog, facet: TagFacet): TagFilter =
    f.copy(selected = f.selected -- tags.tagsOf(facet).map(_.id).toSet)

  /** Options of a facet dropdown: (tag id, label with count), counts over the entries left by the other facets and the
    * search, so choosing a tag never shows a count the result list does not have.
    */
  def facetOptions(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog, facet: TagFacet): Vector[(String, String)] =
    val base = withoutFacet(f, tags, facet)
    tags.tagsOf(facet).map(t => t.id -> withCount(t.label, tagCount(entries, base, tags, t.id)))

  /** Count behind the "All ..." option of a facet dropdown. */
  def facetAllCount(entries: Vector[CatalogEntry], f: TagFilter, tags: ClipTagCatalog, facet: TagFacet): Int =
    filter(entries, withoutFacet(f, tags, facet), tags).size

  /** Handholds counts: every entry once, by its primary hand hold. */
  def handholdCount(entries: Vector[CatalogEntry], handhold: String): Int =
    entries.count(_.primaryHandhold.contains(handhold))

  /** Figure counts: entries of that video figure (figureKey). */
  def figureCount(entries: Vector[CatalogEntry], figureKey: String): Int =
    entries.count(_.figureKey == figureKey)

  /** Entries per author among the given entries. */
  def authorCount(entries: Vector[CatalogEntry], author: String): Int =
    entries.count(_.author.equalsIgnoreCase(author))

  /** " (N)" suffix. */
  def withCount(label: String, n: Int): String = s"$label ($n)"
