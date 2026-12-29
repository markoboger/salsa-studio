package salsa.engine

/** The second header row below the main menu: metadata of the currently shown video / figure in one line
  * (Video, Author, Figure, Level, Style, Tags) plus the live Phrase and Count.
  */
object VideoInfoRow:
  val Fields: Vector[String] = Vector("Video", "Author", "Figure", "Level", "Style", "Tags", "Phrase & Count")

  /** Labels of the given tag ids that belong to the facet, in taxonomy order. */
  def facetLabels(tags: ClipTagCatalog, tagIds: Set[String], facet: TagFacet): Vector[String] =
    tags.tagsOf(facet).filter(t => tagIds.contains(t.id)).map(_.label)

  /** Tags column: positions, handholds, elements and other tags (everything except Style, Level and Figure), without
    * duplicates, in taxonomy order.
    */
  def tagLabels(tags: ClipTagCatalog, tagIds: Set[String], positions: Vector[String], handholds: Vector[String]): Vector[String] =
    val fromTaxonomy = tags.tags.filter(t => tagIds.contains(t.id) && t.facet != TagFacet.Style && t.facet != TagFacet.Level && t.facet != TagFacet.Figure).map(_.label)
    val pos = positions.map(p => if p.endsWith("Position") then p else p + " Position")
    val holds = handholds.filterNot(h => h.isEmpty || h.equalsIgnoreCase("None")).map(h => "Handhold " + h)
    (pos ++ holds ++ fromTaxonomy).distinct

  def joinOrDash(xs: Vector[String]): String = if xs.isEmpty then "\u2014" else xs.mkString(", ")

  /** "Phrase 2 \u00b7 Count 5"; the lead-in before count 1 shows "Count \u2014". */
  def barCount(bar: Int, count: Option[Int], phrases: Int = 0): String =
    val p = if phrases > 1 then s"$bar/$phrases" else bar.toString
    s"Phrase $p \u00b7 Count " + count.fold("\u2014")(_.toString)

  /** The fields of the row as (name, value) pairs, in display order. */
  def fields(
      video: String,
      author: String,
      tags: ClipTagCatalog,
      tagIds: Set[String],
      positions: Vector[String],
      handholds: Vector[String],
      bar: Int,
      count: Option[Int],
      phrases: Int = 0
  ): Vector[(String, String)] =
    Vector(
      "Video" -> (if video.isEmpty then "\u2014" else video),
      "Author" -> (if author.isEmpty then "\u2014" else author),
      "Figure" -> joinOrDash(facetLabels(tags, tagIds, TagFacet.Figure)),
      "Level" -> joinOrDash(facetLabels(tags, tagIds, TagFacet.Level)),
      "Style" -> joinOrDash(facetLabels(tags, tagIds, TagFacet.Style)),
      "Tags" -> joinOrDash(tagLabels(tags, tagIds, positions, handholds)),
      "Phrase & Count" -> barCount(bar, count, phrases)
    )
