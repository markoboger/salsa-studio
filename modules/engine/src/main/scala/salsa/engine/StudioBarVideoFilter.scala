package salsa.engine

/** One video reachable from the Video menu: a Library of Dance take (menuValue = take label) or a YouTube training
  * clip (menuValue = clip id, "yt:..."), with the Position(s) and Handhold(s) it is danced in and its figure name.
  */
final case class StudioVideo(
    menuValue: String,
    figureKey: String,
    figureLabel: String,
    author: String,
    positions: Vector[String],
    handholds: Vector[String]
)

/** The Salsa Studio bar's video filters: Position, Handholds, Figure, Author (None = "All"). Together with the
  * Video menu (Author -> Figure) they give a second way to reach the same videos.
  */
final case class StudioBarSelection(
    position: Option[String] = None,
    handhold: Option[String] = None,
    figure: Option[String] = None,
    author: Option[String] = None
)

object StudioBarVideoFilter:

  val AllPositions: String = "All positions"
  val AllHandholds: String = "All handholds"
  val AllFigures: String   = "All figures"
  val AllAuthors: String   = "All authors"

  val Closed = "Closed"
  val Open   = "Open"
  val Cuddle = "Cuddle"
  val Siete  = "SieteFollower"
  val Sweetheart = "Sweetheart"

  /** "None": closed embrace / no hand-to-hand hold. The other values are the HandHoldChoice holds. */
  val NoneHold: String = "None"
  val HoldOrder: Vector[String] = Vector("LeftRight", "RightLeft", "RightRight", "LeftLeft", "BothHands",
    "CrossHandsRightUp", "CrossHandsLeftUp", NoneHold)
  val PositionOrder: Vector[String] = salsa.dsl.Position.values.toVector.map(_.toString)

  def handholdLabel(h: String): String =
    if h == NoneHold then "None (Closed)"
    else HandHoldChoice.parse(h).fold(h)(HandHoldChoice.label)

  /** Starting hand hold of every YouTube training clip, from the hand analysis
    * (web/public/mocap/training_videos_hand_analysis.json, first entry of handHoldTransitions).
    */
  private val StartHold: Map[String, String] = Map(
    "yt:K9jNJCZ420E:01" -> "BothHands",
    "yt:K9jNJCZ420E:02" -> "LeftRight",
    "yt:K9jNJCZ420E:03" -> "CrossHandsLeftUp",
    "yt:K9jNJCZ420E:04" -> "BothHands",
    "yt:K9jNJCZ420E:05" -> "CrossHandsLeftUp",
    "yt:K9jNJCZ420E:06" -> "CrossHandsRightUp",
    "yt:K9jNJCZ420E:07" -> "CrossHandsLeftUp",
    "yt:K9jNJCZ420E:08" -> "CrossHandsRightUp",
    "yt:K9jNJCZ420E:09" -> "CrossHandsRightUp",
    "yt:K9jNJCZ420E:10" -> "LeftRight",
    "yt:K9jNJCZ420E:11" -> "LeftRight",
    "yt:K9jNJCZ420E:12" -> "LeftRight",
    "yt:K9jNJCZ420E:13" -> "LeftRight",
    "yt:K9jNJCZ420E:14" -> "LeftRight",
    "yt:K9jNJCZ420E:15" -> "LeftRight",
    "yt:K9jNJCZ420E:16" -> "LeftRight",
    "yt:K9jNJCZ420E:17" -> "LeftRight",
    "yt:K9jNJCZ420E:18" -> "LeftRight",
    "yt:K9jNJCZ420E:19" -> "LeftRight",
    "yt:K9jNJCZ420E:20" -> "LeftRight",
    "yt:K9jNJCZ420E:21" -> "LeftRight",
    "yt:K9jNJCZ420E:22" -> "BothHands",
    "yt:K9jNJCZ420E:23" -> "LeftRight",
    "yt:K9jNJCZ420E:24" -> "LeftRight",
    "yt:K9jNJCZ420E:25" -> "CrossHandsLeftUp",
    "yt:K9jNJCZ420E:26" -> "LeftRight",
    "yt:K9jNJCZ420E:27" -> "LeftRight",
    "yt:K9jNJCZ420E:28" -> "LeftRight",
    "yt:K9jNJCZ420E:29" -> "BothHands",
    "yt:K9jNJCZ420E:30" -> "LeftRight",
    "yt:ekuRErhF_l4:01" -> "CrossHandsRightUp",
    "yt:ekuRErhF_l4:02" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:03" -> "BothHands",
    "yt:ekuRErhF_l4:04" -> "LeftRight",
    "yt:ekuRErhF_l4:05" -> "BothHands",
    "yt:ekuRErhF_l4:06" -> "LeftRight",
    "yt:ekuRErhF_l4:07" -> "LeftRight",
    "yt:ekuRErhF_l4:08" -> "LeftRight",
    "yt:ekuRErhF_l4:09" -> "CrossHandsRightUp",
    "yt:ekuRErhF_l4:10" -> "LeftRight",
    "yt:ekuRErhF_l4:11" -> "LeftRight",
    "yt:ekuRErhF_l4:12" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:13" -> "BothHands",
    "yt:ekuRErhF_l4:14" -> "BothHands",
    "yt:ekuRErhF_l4:15" -> "LeftRight",
    "yt:ekuRErhF_l4:16" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:17" -> "RightRight",
    "yt:ekuRErhF_l4:18" -> "LeftRight",
    "yt:ekuRErhF_l4:19" -> "BothHands",
    "yt:ekuRErhF_l4:20" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:21" -> "BothHands",
    "yt:ekuRErhF_l4:22" -> "CrossHandsRightUp",
    "yt:ekuRErhF_l4:23" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:24" -> "LeftRight",
    "yt:ekuRErhF_l4:25" -> "LeftRight",
    "yt:ekuRErhF_l4:26" -> "LeftRight",
    "yt:ekuRErhF_l4:27" -> "CrossHandsRightUp",
    "yt:ekuRErhF_l4:28" -> "LeftRight",
    "yt:ekuRErhF_l4:29" -> "LeftRight",
    "yt:ekuRErhF_l4:30" -> "BothHands",
    "yt:ekuRErhF_l4:31" -> "LeftRight",
    "yt:ekuRErhF_l4:32" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:33" -> "LeftRight",
    "yt:ekuRErhF_l4:34" -> "LeftRight",
    "yt:ekuRErhF_l4:35" -> "LeftRight",
    "yt:ekuRErhF_l4:36" -> "LeftRight",
    "yt:ekuRErhF_l4:37" -> "LeftRight",
    "yt:ekuRErhF_l4:38" -> "BothHands",
    "yt:ekuRErhF_l4:39" -> "RightRight",
    "yt:ekuRErhF_l4:40" -> "LeftRight",
    "yt:ekuRErhF_l4:41" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:42" -> "BothHands",
    "yt:ekuRErhF_l4:43" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:44" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:45" -> "LeftRight",
    "yt:ekuRErhF_l4:46" -> "LeftRight",
    "yt:ekuRErhF_l4:47" -> "BothHands",
    "yt:ekuRErhF_l4:48" -> "BothHands",
    "yt:ekuRErhF_l4:49" -> "LeftRight",
    "yt:ekuRErhF_l4:50" -> "CrossHandsLeftUp",
    "yt:ekuRErhF_l4:51" -> "CrossHandsRightUp",
    "yt:ekuRErhF_l4:52" -> "LeftRight",
    "yt:ekuRErhF_l4:53" -> "LeftRight",
    "yt:ekuRErhF_l4:54" -> "LeftRight"
  )

  private def text(c: YoutubeTrainingClip): String =
    (c.slug + " " + c.onScreenLabel + " " + c.category.getOrElse("")).toLowerCase

  private def isClosed(c: YoutubeTrainingClip): Boolean =
    val t = text(c)
    (t.contains("closed") || t.contains("cerrado")) && !t.contains("transition")

  private def isTransition(c: YoutubeTrainingClip): Boolean =
    val t = text(c)
    t.contains("transition") && (t.contains("closed") || t.contains("cerrado"))

  private def isSiete(c: YoutubeTrainingClip): Boolean =
    c.slug.toLowerCase.startsWith("siete") || c.category.exists(_.toLowerCase.contains("siete"))

  private def isCuddle(c: YoutubeTrainingClip): Boolean =
    c.category.exists(_.toLowerCase.contains("abrazando")) || c.slug.toLowerCase.contains("candado") ||
      text(c).contains("cuddle")

  /** Abrazala (R to R): an embracing figure, listed under Cuddle as a further position; it still starts in Open. */
  private def isAbrazala(c: YoutubeTrainingClip): Boolean = text(c).contains("abrazala")

  private def isSweetheart(c: YoutubeTrainingClip): Boolean =
    text(c).contains("sweetheart")

  /** Further positions a clip passes through, besides its starting position (the head of positionsOf, which the
    * boards' known start state uses). Appended, never put first, so the starting position stays unchanged.
    */
  private def furtherPositions(c: YoutubeTrainingClip): Vector[String] =
    (if isSiete(c) then Vector(Siete) else Vector.empty) ++ (if isCuddle(c) || isAbrazala(c) then Vector(Cuddle) else Vector.empty) ++
      (if isSweetheart(c) then Vector(Sweetheart) else Vector.empty)

  /** Positions of a clip: Closed for the closed basic step, Closed and Open for the closed-open transition,
    * SieteFollower for the Siete family, Cuddle for the embracing figures (Abrazando, Candado), else Open.
    */
  def positionsOf(c: YoutubeTrainingClip): Vector[String] =
    if isTransition(c) then Vector(Closed, Open)
    else if isClosed(c) then Vector(Closed)
    else
      val extra = (if isSiete(c) then Vector(Siete) else Vector.empty) ++ (if isCuddle(c) then Vector(Cuddle) else Vector.empty)
      if extra.isEmpty then Vector(Open) ++ furtherPositions(c).filterNot(_ == Open)
      else (extra ++ furtherPositions(c)).distinct

  /** Handholds of a clip: the video category where it names the hold ("A una mano (R to R)", "Con dos manos
    * (cruzadas)"), "None" for the closed embrace, else the analysed starting hold.
    */
  def handholdsOf(c: YoutubeTrainingClip): Vector[String] =
    val cat = c.category.getOrElse("").toLowerCase
    if isClosed(c) then Vector(NoneHold)
    else if cat.contains("r to r") then Vector("RightRight")
    else if cat.contains("cruzadas") then Vector("CrossHandsRightUp", "CrossHandsLeftUp")
    else Vector(StartHold.getOrElse(c.id, "LeftRight"))

  private def libraryVideo(t: CaptureTake): StudioVideo =
    val (pos, hold) = t match
      case CaptureTake.BasicStep => (Vector(Closed), Vector(NoneHold))
      case _                     => (Vector(Open), Vector("LeftRight"))
    StudioVideo(t.label, "lib:" + t.id, t.label, t.author, pos, hold)

  private def clipVideo(c: YoutubeTrainingClip): StudioVideo =
    StudioVideo(c.id, "slug:" + c.slug.toLowerCase, c.menuLabel, c.author, positionsOf(c), handholdsOf(c))

  private var cachedCatalogRef: Vector[YoutubeTrainingClip] = null
  private var cachedVideos: Vector[StudioVideo] = Vector.empty

  /** Every video of the Video menu, in its order: the Library of Dance takes, then the YouTube training clips.
    * Cached by reference equality on YoutubeTrainingClips.catalog so per-frame or UI queries never re-parse all clips.
    */
  def Videos: Vector[StudioVideo] =
    val cat = YoutubeTrainingClips.catalog
    if !(cat eq cachedCatalogRef) then
      cachedVideos = CaptureTake.values.toVector.map(libraryVideo) ++ cat.map(clipVideo)
      cachedCatalogRef = cat
    cachedVideos

  def videoOf(menuValue: String): Option[StudioVideo] = Videos.find(_.menuValue == menuValue)

  private def matches(v: StudioVideo, s: StudioBarSelection): Boolean =
    s.position.forall(v.positions.contains) && s.handhold.forall(v.handholds.contains) &&
      s.figure.forall(_ == v.figureKey) && s.author.forall(_.equalsIgnoreCase(v.author))

  /** Videos matching the selection. */
  def matching(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): Vector[StudioVideo] =
    videos.filter(matches(_, s))

  private def ordered(values: Vector[String], order: Vector[String]): Vector[String] =
    val set = values.toSet
    order.filter(set.contains) ++ values.distinct.filterNot(order.contains)

  /** Position options: every position of the catalog (Position does not depend on the other filters). */
  def positionOptions(videos: Vector[StudioVideo] = Videos): Vector[String] =
    ordered(videos.flatMap(_.positions), PositionOrder)

  /** Handhold options among the videos of the chosen position. */
  def handholdOptions(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): Vector[String] =
    ordered(matching(StudioBarSelection(position = s.position), videos).flatMap(_.handholds), HoldOrder)

  /** Figure options (figure keys) among the videos of the chosen position and handhold, in catalog order. */
  def figureOptions(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): Vector[String] =
    matching(StudioBarSelection(position = s.position, handhold = s.handhold), videos).map(_.figureKey).distinct

  def figureLabel(key: String, videos: Vector[StudioVideo] = Videos): String =
    videos.find(_.figureKey == key).fold(key)(_.figureLabel)

  /** Author options among the videos of the chosen position, handhold and figure. */
  def authorOptions(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): Vector[String] =
    val found = matching(StudioBarSelection(s.position, s.handhold, s.figure, None), videos).map(_.author).distinct
    YoutubeTrainingClips.MenuAuthors.filter(found.contains) ++ found.filterNot(YoutubeTrainingClips.MenuAuthors.contains)

  /** Drops the parts of a selection that no longer fit the choices before them (Position -> Handholds -> Figure ->
    * Author), so changing or clearing a filter never leaves an impossible combination.
    */
  def normalize(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): StudioBarSelection =
    val p = s.position.filter(positionOptions(videos).contains)
    val h = s.handhold.filter(handholdOptions(StudioBarSelection(position = p), videos).contains)
    val f = s.figure.filter(figureOptions(StudioBarSelection(position = p, handhold = h), videos).contains)
    val a = s.author.filter(authorOptions(StudioBarSelection(p, h, f, None), videos).contains)
    StudioBarSelection(p, h, f, a)

  /** The video a selection opens: only once exactly one video matches and a Figure or an Author is chosen
    * (Position / Handholds alone only narrow the lists).
    */
  def resolve(s: StudioBarSelection, videos: Vector[StudioVideo] = Videos): Option[StudioVideo] =
    if s.figure.isEmpty && s.author.isEmpty then None
    else
      matching(s, videos) match
        case Vector(one) => Some(one)
        case _           => None

  /** The selection shown in the bar for a video opened elsewhere (e.g. via the Video menu). */
  def selectionFor(menuValue: String, videos: Vector[StudioVideo] = Videos): Option[StudioBarSelection] =
    videos.find(_.menuValue == menuValue).map { v =>
      StudioBarSelection(v.positions.headOption, v.handholds.headOption, Some(v.figureKey), Some(v.author))

    }

  /** The Figure dropdown value prefix of a video figure (figureKey of StudioBarVideoFilter). */
  val VideoFigurePrefix: String = "video:"

  /** The videos reachable from the existing Salsa Studio bar dropdowns: a position chosen, matching that position and,
    * while the Handholds dropdown is usable (Position Open), the chosen hand hold. No position ("Play figure"): no videos.
    */
  def barVideos(position: Option[String], handhold: Option[String], videos: Vector[StudioVideo] = Videos): Vector[StudioVideo] =
    position match
      case None    => Vector.empty
      case Some(p) =>
        val hold = if p == Open then handhold else None
        matching(StudioBarSelection(position = Some(p), handhold = hold), videos)

  /** The video figures offered in the existing Figure dropdown for the chosen position / hand hold: (figureKey, label). */
  def barFigureOptions(position: Option[String], handhold: Option[String], videos: Vector[StudioVideo] = Videos): Vector[(String, String)] =
    barVideos(position, handhold, videos).map(v => v.figureKey -> v.figureLabel).distinct

  /** The video authors in the Author dropdown for the chosen position / hand hold / video figure (None = any figure). */
  /** Videos of the chosen position (any hand hold): the Author list of a chosen video figure offers every author
    * who dances that figure in that position, even if the author's clip starts in another analysed hand hold.
    */
  def barPositionVideos(position: Option[String], videos: Vector[StudioVideo] = Videos): Vector[StudioVideo] =
    position match
      case None    => Vector.empty
      case Some(p) => matching(StudioBarSelection(position = Some(p)), videos)

  /** The video authors in the Author dropdown for the chosen position / hand hold / video figure (None = any figure). */
  def barAuthorOptions(position: Option[String], handhold: Option[String], figureKey: Option[String], videos: Vector[StudioVideo] = Videos): Vector[String] =
    val pool = figureKey match
      case Some(_) => barPositionVideos(position, videos)
      case None    => barVideos(position, handhold, videos)
    val found = pool.filter(v => figureKey.forall(_ == v.figureKey)).map(_.author).distinct
    YoutubeTrainingClips.MenuAuthors.filter(found.contains) ++ found.filterNot(YoutubeTrainingClips.MenuAuthors.contains)

  /** The video opened once a video figure and an author are chosen (the first matching clip if several). */
  def barResolve(position: Option[String], handhold: Option[String], figureKey: Option[String], author: Option[String],
      videos: Vector[StudioVideo] = Videos): Option[StudioVideo] =
    (figureKey, author) match
      case (Some(f), Some(a)) =>
        def fits(v: StudioVideo): Boolean = v.figureKey == f && v.author.equalsIgnoreCase(a)
        // prefer a clip of the chosen hand hold, else the author's clip of that figure in the chosen position
        barVideos(position, handhold, videos).find(fits).orElse(barPositionVideos(position, videos).find(fits))
      case _ => None

  /** " (N)" suffix of the subtree counts. */
  def withCount(label: String, n: Int): String = s"$label ($n)"

  /** Position dropdown: videos in that position (its subtree). */
  def positionVideoCount(position: String, videos: Vector[StudioVideo] = Videos): Int =
    videos.count(_.positions.contains(position))

  /** Handholds dropdown: videos of the chosen position (Open) with that hand hold. */
  def handholdVideoCount(position: Option[String], handhold: String, videos: Vector[StudioVideo] = Videos): Int =
    position match
      case None    => videos.count(_.handholds.contains(handhold))
      case Some(p) => matching(StudioBarSelection(position = Some(p), handhold = Some(handhold)), videos).size

  /** Figure dropdown: authors the Author dropdown offers for that video figure (the Setenta rule: every author of the
    * figure in the chosen position), so the count equals the number of author choices behind the figure.
    */
  def figureAuthorCount(position: Option[String], handhold: Option[String], figureKey: String, videos: Vector[StudioVideo] = Videos): Int =
    barAuthorOptions(position, handhold, Some(figureKey), videos).size

  /** Author dropdown: clips of that author for the chosen video figure in the chosen position. */
  def authorClipCount(position: Option[String], figureKey: Option[String], author: String, videos: Vector[StudioVideo] = Videos): Int =
    barPositionVideos(position, videos).count(v => figureKey.forall(_ == v.figureKey) && v.author.equalsIgnoreCase(author))

  /** Cascading non-empty default, Position -> Handholds: the first hand hold (display order) with at least one video in
    * the chosen position, if the current hand hold has none there. None: keep the current hand hold.
    */
  def defaultHandHold(position: Option[String], current: Option[String], handholds: Vector[String], videos: Vector[StudioVideo] = Videos): Option[String] =
    position match
      case Some(p) if p == Open && current.forall(h => handholdVideoCount(Some(p), h, videos) == 0) =>
        handholds.find(h => handholdVideoCount(Some(p), h, videos) > 0)
      case _ => None

  /** Cascading non-empty default, Position / Handholds -> Figure: the first video figure in the Figure dropdown with at
    * least one author behind it. None: no video figure is offered there.
    */
  def defaultVideoFigure(position: Option[String], handhold: Option[String], videos: Vector[StudioVideo] = Videos): Option[String] =
    barFigureOptions(position, handhold, videos).map(_._1).find(k => figureAuthorCount(position, handhold, k, videos) > 0)

  /** Cascading non-empty default, Figure -> Author: the first author the Author dropdown offers for the video figure. */
  def defaultAuthor(position: Option[String], handhold: Option[String], figureKey: Option[String], videos: Vector[StudioVideo] = Videos): Option[String] =
    figureKey.flatMap(f => barAuthorOptions(position, handhold, Some(f), videos).headOption)

  /** Option value prefix of one individual video in the Figure dropdown (followed by the video's menuValue). */
  val VideoClipPrefix: String = "videoclip:"

  /** The videos of the Figure dropdown, one entry per video (videos that share a figure key, e.g. El Uno or Setenta of
    * two authors, stay separate entries), in dropdown order.
    */
  def barVideoEntries(position: Option[String], handhold: Option[String], videos: Vector[StudioVideo] = Videos): Vector[StudioVideo] =
    barVideos(position, handhold, videos)

  /** Display labels of a video list: a label that occurs more than once gets " (1)", " (2)", ... in list order; a label
    * that occurs once stays unchanged. The trailing " (N)" author count is not part of the label here.
    */
  def disambiguateLabels(labels: Vector[String]): Vector[String] =
    val counts = labels.groupBy(identity).view.mapValues(_.size).toMap
    val seen = scala.collection.mutable.Map.empty[String, Int]
    labels.map { l =>
      if counts.getOrElse(l, 0) <= 1 then l
      else
        val n = seen.getOrElse(l, 0) + 1
        seen(l) = n
        s"$l ($n)"
    }

  /** Next (+1) / previous (-1) entry of a list, wrapping around; None for an empty list. An unknown current entry
    * starts at the first (next) or last (previous) entry.
    */
  def stepInList(list: Vector[String], current: Option[String], delta: Int): Option[String] =
    if list.isEmpty then None
    else
      current.flatMap(c => list.indexOf(c) match { case -1 => None; case i => Some(i) }) match
        case Some(i) => Some(list(((i + delta) % list.size + list.size) % list.size))
        case None    => Some(if delta >= 0 then list.head else list.last)
