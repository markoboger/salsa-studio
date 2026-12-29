package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import salsa.dsl.Position

/** The existing Salsa Studio bar dropdowns (Position, Handholds, Figure) plus the new Author dropdown as a way to videos. */
class StudioBarVideoFilterSpec extends AnyFunSuite:
  import StudioBarVideoFilter.*

  test("catalog: the 6 Library of Dance takes plus the 84 YouTube training clips, same videos as the Video menu") {
    assert(Videos.size == 6 + 84)
    assert(Videos.map(_.menuValue).distinct.size == Videos.size)
    assert(Videos.map(_.author).distinct.toSet == YoutubeTrainingClips.MenuAuthors.toSet)
  }

  test("positions and handholds are derived from the clips") {
    assert(videoOf("yt:K9jNJCZ420E:01").get.positions == Vector(Closed))
    assert(videoOf("yt:K9jNJCZ420E:01").get.handholds == Vector(NoneHold))
    assert(videoOf("yt:K9jNJCZ420E:02").get.positions == Vector(Open))
    assert(videoOf("yt:K9jNJCZ420E:03").get.positions == Vector(Closed, Open))
    assert(videoOf("yt:ekuRErhF_l4:24").get.handholds == Vector("RightRight"))
    assert(videoOf("yt:ekuRErhF_l4:45").get.positions == Vector(Siete))
    assert(videoOf("yt:ekuRErhF_l4:13").get.positions == Vector(Cuddle))
  }

  test("handhold labels are English") {
    assert(handholdLabel(NoneHold) == "None (Closed)")
    assert(handholdLabel("LeftRight") == "Left\u2013Right")
    assert(handholdLabel("CrossHandsRightUp") == "Cross Hands (Right Up)")
  }

  test("no position (Play figure): no videos in the Figure dropdown") {
    assert(barFigureOptions(None, Some("LeftRight")).isEmpty)
    assert(barAuthorOptions(None, None, None).isEmpty)
  }

  test("Position Closed lists the closed videos; the (disabled) hand hold does not filter there") {
    val figs = barFigureOptions(Some(Closed), Some("LeftRight")).map(_._1)
    assert(figs.contains("lib:basic"))
    assert(figs.contains("slug:basicstep_closed"))
    assert(figs.contains("slug:basicstep_closed_open_transition"))
    assert(!figs.contains("slug:enchufla"))
    assert(barFigureOptions(Some(Closed), Some("RightRight")) == barFigureOptions(Some(Closed), Some("LeftRight")))
  }

  test("Position Open + a hand hold lists the open videos of that hand hold") {
    val lr = barFigureOptions(Some(Open), Some("LeftRight")).map(_._1)
    assert(lr.contains("slug:basicstep_open"))
    assert(lr.contains("lib:crossbody-lead"))
    assert(!lr.contains("slug:basicstep_closed"))
    val rr = barFigureOptions(Some(Open), Some("RightRight")).map(_._1)
    // Abrazala is now listed under Cuddle as well, but still starts in Open (Right-Right hand hold)
    assert(rr.contains("slug:abrazala"))
    assert(rr.contains("slug:dedo"))
    assert(!rr.contains("lib:crossbody-lead"))
  }

  test("Siete and Cuddle positions list their figures") {
    assert(barFigureOptions(Some(Siete), None).map(_._1).contains("slug:siete"))
    assert(barFigureOptions(Some(Cuddle), None).map(_._1).contains("slug:candado"))
  }

  test("Author lists the authors of the chosen video figure") {
    val both = HoldOrder.flatMap(h => barAuthorOptions(Some(Open), Some(h), Some("slug:setenta"))).distinct
    assert(both.toSet == Set("Yant y Polina (Poly Na)", "jose lunares 2"))
    assert(barAuthorOptions(Some(Open), videoOf("yt:K9jNJCZ420E:07").get.handholds.headOption, Some("slug:dilequeno")) == Vector("Yant y Polina (Poly Na)"))
    assert(barAuthorOptions(Some(Closed), None, Some("lib:basic")) == Vector("Library of Dance"))
  }

  test("a video opens only once a video figure AND an author are chosen") {
    assert(barResolve(Some(Open), Some("LeftRight"), Some("slug:setenta"), None).isEmpty)
    assert(barResolve(Some(Open), Some("LeftRight"), None, Some("jose lunares 2")).isEmpty)
    val joseHold = videoOf("yt:ekuRErhF_l4:01").get.handholds.headOption
    assert(barResolve(Some(Open), joseHold, Some("slug:setenta"), Some("jose lunares 2")).map(_.menuValue) ==
      Some("yt:ekuRErhF_l4:01"))
    assert(barResolve(Some(Open), Some("LeftRight"), Some("slug:setenta"), Some("Yant y Polina (Poly Na)")).map(_.menuValue) ==
      Some("yt:K9jNJCZ420E:20"))
    assert(barResolve(Some(Closed), None, Some("slug:basicstep_closed"), Some("Yant y Polina (Poly Na)")).map(_.menuValue) ==
      Some("yt:K9jNJCZ420E:01"))
    assert(barResolve(Some(Closed), None, Some("lib:basic"), Some("Library of Dance")).map(_.menuValue) == Some("BasicStep"))
  }

  test("every video is reachable through Position, Figure and Author") {
    Videos.foreach { v =>
      val pos = v.positions.head
      val hold = if pos == Open then v.handholds.headOption else None
      assert(barFigureOptions(Some(pos), hold).exists(_._1 == v.figureKey), v.menuValue)
      assert(barAuthorOptions(Some(pos), hold, Some(v.figureKey)).contains(v.author), v.menuValue)
      assert(barResolve(Some(pos), hold, Some(v.figureKey), Some(v.author)).exists(w => w.figureKey == v.figureKey && w.author == v.author), v.menuValue)
    }
  }

class StudioBarAuthorAcrossHandHoldsSpec extends AnyFunSuite:
  import StudioBarVideoFilter.*

  test("Setenta in Open / Left-Right offers both authors, and jose lunares 2 opens his Setenta") {
    assert(barFigureOptions(Some(Open), Some("LeftRight")).exists(_._1 == "slug:setenta"))
    assert(barAuthorOptions(Some(Open), Some("LeftRight"), Some("slug:setenta")).toSet ==
      Set("Yant y Polina (Poly Na)", "jose lunares 2"))
    assert(barResolve(Some(Open), Some("LeftRight"), Some("slug:setenta"), Some("jose lunares 2")).map(_.menuValue) ==
      Some("yt:ekuRErhF_l4:01"))
  }

  test("English dropdown labels: none, Right Turn, in place; legacy German labels still parse") {
    assert(FigureTree.label(FigureVariant.NoFigure) == "\u2014 none \u2014")
    assert(FigureTree.label(FigureVariant.LadyRightTurn) == "Right Turn")
    assert(FigureTree.parse("Damenrechtsdrehung") == Some(FigureVariant.LadyRightTurn))
    assert(TravelChoice.label(salsa.dsl.CoordinationTravel.InPlace) == "\u2014 in place \u2014")
    assert(TravelChoice.parse("\u2014 am Platz \u2014") == Some(salsa.dsl.CoordinationTravel.InPlace))
  }

class StudioBarSubtreeCountSpec extends AnyFunSuite:
  import StudioBarVideoFilter.*

  test("subtree counts: \" (N)\" suffix") {
    assert(withCount("Open", 78) == "Open (78)")
    assert(withCount("HalfOpen", 0) == "HalfOpen (0)")
  }

  test("Position counts: videos in that position's subtree") {
    for p <- Position.values.map(_.toString) do
      assert(positionVideoCount(p) == Videos.count(_.positions.contains(p)), p)
    assert(positionVideoCount(Open) == 78)
    assert(positionVideoCount("Closed") == 3)
  }

  test("Handholds counts: videos of the position with that hand hold; equal the videos behind the next dropdown") {
    val holds = HandHoldChoice.Options.map((h, _) => HandHoldChoice.value(h))
    for h <- holds do
      assert(handholdVideoCount(Some(Open), h) == barVideos(Some(Open), Some(h)).size, h)
      assert(barFigureOptions(Some(Open), Some(h)).nonEmpty == (handholdVideoCount(Some(Open), h) > 0), h)
    assert(handholdVideoCount(Some(Open), "LeftRight") == 36)
  }

  test("Figure counts equal the number of authors the Author dropdown offers (Setenta rule: both authors)") {
    val holds = None +: HandHoldChoice.Options.map((h, _) => Some(HandHoldChoice.value(h)))
    for p <- Position.values.map(_.toString); h <- holds do
      for (k, _) <- barFigureOptions(Some(p), h) do
        assert(figureAuthorCount(Some(p), h, k) == barAuthorOptions(Some(p), h, Some(k)).size)
        assert(figureAuthorCount(Some(p), h, k) >= 1, s"$p $h $k")
    assert(figureAuthorCount(Some(Open), Some("LeftRight"), "slug:setenta") == 2)
  }

  test("Author counts: clips of that author for the chosen figure in the position, at least 1") {
    for a <- barAuthorOptions(Some(Open), Some("LeftRight"), Some("slug:setenta")) do
      assert(authorClipCount(Some(Open), Some("slug:setenta"), a) >= 1, a)
    assert(barAuthorOptions(Some(Open), Some("LeftRight"), Some("slug:setenta")).map(authorClipCount(Some(Open), Some("slug:setenta"), _)).sum ==
      barPositionVideos(Some(Open)).count(_.figureKey == "slug:setenta"))
  }

  test("Videos caches the derived catalog across repeated calls while YoutubeTrainingClips.catalog is unchanged") {
    val first  = Videos
    val second = Videos
    assert(first eq second)
    assert(first.size == CaptureTake.values.length + YoutubeTrainingClips.catalog.size)
  }

class StudioBarCascadeDefaultSpec extends AnyFunSuite:
  import StudioBarVideoFilter.*
  val holds: Vector[String] = HandHoldChoice.Options.map((h, _) => HandHoldChoice.value(h))

  test("Position Open -> Handholds: a hand hold with 0 videos moves to the first hand hold with videos") {
    assert(defaultHandHold(Some(Open), Some("RightLeft"), holds) == Some("LeftRight"))
    assert(defaultHandHold(Some(Open), Some("LeftLeft"), holds) == Some("LeftRight"))
    // a hand hold that has videos stays
    assert(defaultHandHold(Some(Open), Some("RightRight"), holds) == None)
    assert(defaultHandHold(Some(Open), Some("LeftRight"), holds) == None)
    // hand holds are not used outside Open
    assert(defaultHandHold(Some("Closed"), Some("LeftRight"), holds) == None)
    assert(defaultHandHold(None, Some("LeftRight"), holds) == None)
  }

  test("Position / Handholds -> Figure: the first video figure with authors; none without a position") {
    assert(defaultVideoFigure(None, Some("LeftRight")) == None)
    for p <- Position.values.map(_.toString); h <- holds.map(Some(_)) do
      defaultVideoFigure(Some(p), h) match
        case Some(k) =>
          assert(barFigureOptions(Some(p), h).head._1 == k || figureAuthorCount(Some(p), h, barFigureOptions(Some(p), h).head._1) == 0)
          assert(figureAuthorCount(Some(p), h, k) >= 1)
        case None => assert(barFigureOptions(Some(p), h).isEmpty, s"$p $h")
    assert(defaultVideoFigure(Some(Open), Some("LeftRight")) == Some(barFigureOptions(Some(Open), Some("LeftRight")).head._1))
  }

  test("Figure -> Author: the first matching author, and it resolves to a video") {
    assert(defaultAuthor(Some(Open), Some("LeftRight"), None) == None)
    val a = defaultAuthor(Some(Open), Some("LeftRight"), Some("slug:setenta"))
    assert(a == barAuthorOptions(Some(Open), Some("LeftRight"), Some("slug:setenta")).headOption)
    assert(barResolve(Some(Open), Some("LeftRight"), Some("slug:setenta"), a).isDefined)
    for p <- Position.values.map(_.toString); (k, _) <- barFigureOptions(Some(p), Some("LeftRight")) do
      val au = defaultAuthor(Some(p), Some("LeftRight"), Some(k))
      assert(au.isDefined && barResolve(Some(p), Some("LeftRight"), Some(k), au).isDefined, s"$p $k")
  }

class StudioBarPositionEnrichmentSpec extends AnyFunSuite:
  import StudioBarVideoFilter.*

  private def readFile(path: String): String =
    scalajs.js.Dynamic.global.require("fs").readFileSync(path, "UTF-8").asInstanceOf[String]

  /** takes + 84 Cuban clips + finished extra batches, as in the browser. */
  private lazy val allVideos: Vector[StudioVideo] =
    val index = PromptHmrTrainingIndex.decode(readFile("web/public/mocap/training_prompthmr/index.json"))
    val extra = ExtraTrainingClips.finishedClips(index)
    Videos ++ extra.filterNot(c => Videos.exists(_.menuValue == c.id)).map { c =>
      StudioVideo(c.id, "slug:" + c.slug.toLowerCase, c.menuLabel, c.author, positionsOf(c), handholdsOf(c))
    }

  test("Sweetheart clips are danced in Sweetheart (after their Open start)") {
    val sw = allVideos.filter(_.menuValue.startsWith("yt:library_of_dance_more:sw"))
    assert(sw.size == 3, sw.map(_.menuValue))
    sw.foreach(v => assert(v.positions == Vector(Open, Sweetheart), v.menuValue))
    val combo = allVideos.find(_.menuValue == "yt:library_of_dance_more:wim").get
    assert(combo.positions == Vector(Open, Sweetheart))
    assert(allVideos.count(_.positions.contains(Sweetheart)) == 4)
  }

  test("Abrazala is a Cuddle figure (after its Open start)") {
    assert(allVideos.find(_.menuValue == "yt:ekuRErhF_l4:24").get.positions == Vector(Open, Cuddle))
    assert(allVideos.count(_.positions.contains(Cuddle)) == 6)
  }

  test("Siete family including Siete Setenta is SieteFollower") {
    assert(allVideos.count(_.positions.contains(Siete)) == 6)
    assert(allVideos.find(_.menuValue == "yt:ekuRErhF_l4:03").get.positions == Vector(Siete))
  }

  test("the starting position (head) stays as before, so knownStartState and the boards do not change") {
    allVideos.filter(_.menuValue.startsWith("yt:")).foreach { v =>
      val clip = YoutubeTrainingClips.catalog.find(_.id == v.menuValue).orElse(
        ExtraTrainingClips.finishedClips(PromptHmrTrainingIndex.decode(readFile("web/public/mocap/training_prompthmr/index.json")))
          .find(_.id == v.menuValue))
      clip.foreach { c =>
        val (pos, _) = YoutubeClipBoard.knownStartState(c)
        assert(pos.map(_.toString) == v.positions.headOption.flatMap(p => Position.values.find(_.toString == p)).map(_.toString), v.menuValue)
      }
    }
    assert(allVideos.find(_.menuValue == "yt:library_of_dance_more:swb").flatMap(v => Position.values.find(_.toString == v.positions.head)) == Some(Position.Open))
    assert(allVideos.find(_.menuValue == "yt:K9jNJCZ420E:03").get.positions == Vector(Closed, Open))
  }

  test("every position of every video is a Position enum value") {
    val names = Position.values.map(_.toString).toSet
    allVideos.foreach(v => v.positions.foreach(p => assert(names.contains(p), s"${v.menuValue}: $p")))
  }

class StudioBarDuplicateVideoSpec extends AnyFunSuite:
  test("videos sharing a figure key stay separate entries of the Figure dropdown") {
    val entries = StudioBarVideoFilter.barVideoEntries(Some(StudioBarVideoFilter.Open), None)
    val elUno = entries.filter(_.figureKey.endsWith("eluno"))
    assert(elUno.size >= 2, elUno.map(_.menuValue).toString)
    assert(elUno.map(_.menuValue).distinct.size == elUno.size)
    assert(entries.map(_.menuValue).distinct.size == entries.size)
  }

  test("duplicate display names get (1), (2), ...; unique names stay unchanged") {
    assert(StudioBarVideoFilter.disambiguateLabels(Vector("El Uno", "Setenta", "El Uno", "Sombrero", "Setenta")) ==
      Vector("El Uno (1)", "Setenta (1)", "El Uno (2)", "Sombrero", "Setenta (2)"))
    assert(StudioBarVideoFilter.disambiguateLabels(Vector("A", "B")) == Vector("A", "B"))
    assert(StudioBarVideoFilter.disambiguateLabels(Vector.empty) == Vector.empty)
  }

  test("ArrowDown / ArrowUp step to the next / previous video of the filtered list, wrapping around") {
    val list = Vector("a", "b", "c")
    assert(StudioBarVideoFilter.stepInList(list, Some("a"), 1) == Some("b"))
    assert(StudioBarVideoFilter.stepInList(list, Some("c"), 1) == Some("a"))
    assert(StudioBarVideoFilter.stepInList(list, Some("a"), -1) == Some("c"))
    assert(StudioBarVideoFilter.stepInList(list, Some("b"), -1) == Some("a"))
    assert(StudioBarVideoFilter.stepInList(list, None, 1) == Some("a"))
    assert(StudioBarVideoFilter.stepInList(list, None, -1) == Some("c"))
    assert(StudioBarVideoFilter.stepInList(list, Some("zz"), 1) == Some("a"))
    assert(StudioBarVideoFilter.stepInList(Vector.empty, None, 1) == None)
  }

  test("the Controls bar is a collapsible bar of its own, labelled Controls, next to Sound") {
    assert(UiBar.values.contains(UiBar.Controls))
    assert(CollapsibleBars.MenuLabel == "Controls")
    val wide = CollapsibleBars.defaultState(narrow = false)
    assert(!wide(UiBar.Controls)) // collapsed by default
    assert(CollapsibleBars.toggle(wide, UiBar.Controls, narrow = false)(UiBar.Controls))
    assert(!CollapsibleBars.toggle(wide, UiBar.Controls, narrow = false)(UiBar.Sound))
  }

class UnifiedPositionDropdownSpec extends AnyFunSuite:
  import salsa.dsl.Position

  test("the unified Position dropdown lists every Studio position, including the ones without videos (0)") {
    val names = Position.values.toVector.map(_.toString)
    assert(names == Vector("Closed", "HalfOpen", "Open", "Cuddle", "Sweetheart", "ShadowFollower", "ShadowLeader",
      "SieteFollower", "FalseSieteFollower", "SieteLeader", "FalseSieteLeader"))
    val zero = names.filter(p => ClipTags.positionAnyCount(StudioBarVideoFilter.Videos.map(v =>
      CatalogEntry(v.menuValue, v.menuValue, v.figureLabel, v.author, "youtube", v.positions, v.handholds, v.figureKey, Set.empty)), p) == 0)
    assert(zero.contains("HalfOpen"))
    assert(zero.contains("ShadowFollower") && zero.contains("ShadowLeader"))
    assert(zero.contains("FalseSieteFollower") && zero.contains("FalseSieteLeader") && zero.contains("SieteLeader"))
  }

  test("positions of the Studio dropdown missing from the Tags Position facet are kept in the union") {
    val tagPositions = Set("Closed", "Open", "Cuddle", "Sweetheart", "SieteFollower")
    val union = Position.values.toVector.map(_.toString)
    assert(tagPositions.subsetOf(union.toSet))
    assert(union.filterNot(tagPositions.contains) == Vector("HalfOpen", "ShadowFollower", "ShadowLeader",
      "FalseSieteFollower", "SieteLeader", "FalseSieteLeader"))
  }
