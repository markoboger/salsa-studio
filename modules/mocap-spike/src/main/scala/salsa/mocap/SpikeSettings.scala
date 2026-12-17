package salsa.mocap

import scala.util.Try
import salsa.dsl.{CaptureSource, CapturedFigure}
import salsa.engine.Tempo
import salsa.figures.CapturedFigures

/** What the spike viewer shows, read from the page's query string:
  *   clip=ID       the capture: gvhmr (real GVHMR reconstruction), standin (MediaPipe dummies), smplx (GVHMR on the
  *                 SMPL-X Neutral body) or smplh (GVHMR on the AMASS SMPL-H Neutral body)
  *   figure=NAME   the captured figure (default: the first one offered)
  *   bpm=N         studio tempo (clamped to the studio's range; default: the dancers' own tempo in the video)
  *   count=N       hold the pose of count N (1-based, may be fractional) instead of playing
  *   from=A&to=B   play only the counts A..B of the figure (e.g. 1-4, 5-8)
  *   bar=N         take the counts from bar N of the clip (1 = the first bar)
  *   once=1        play the counts once and hold the last pose instead of looping
  *   mirror=1      show the dancers mirrored left/right
  *   phase=X       start X counts into the played counts
  */
final case class SpikeSettings(
    captured: CapturedFigure,
    bpm: Double,
    heldCount: Option[Double],
    base: Option[CapturedFigure] = None,
    silent: Boolean = false
):
  /** The figure before the controls (bar 1, all counts): the reference for bar numbers. */
  def reference: CapturedFigure = base.getOrElse(captured)

  /** The bar of the clip (1-based, bar 1 starts at the reference's count 1) shown at a clip time. */
  def barAt(clipTime: Double): Int = SpikeSettings.barAt(reference, clipTime)

  /** How many bars of the figure the clip holds (the bar selector's choices). */
  def barsInClip: Int = math.max(1, reference.binding.barsInClip)

object SpikeSettings:
  def parseQuery(query: String): Map[String, String] =
    query.stripPrefix("?").split("&").toList.filter(_.nonEmpty).flatMap { kv =>
      kv.split("=", 2) match
        case Array(k, v) => Some(decode(k) -> decode(v))
        case Array(k)    => Some(decode(k) -> "")
        case _           => None
    }.toMap

  private def decode(s: String): String = java.net.URLDecoder.decode(s, "UTF-8")

  private def flag(q: Map[String, String], key: String): Boolean =
    q.get(key).exists(v => Set("", "1", "true", "yes", "on").contains(v.trim.toLowerCase))

  def fromQuery(query: String, figures: List[CapturedFigure] = CapturedFigures.all,
      defaultBpm: Option[Double] = None): SpikeSettings =
    val q        = parseQuery(query)
    val offered  = q.get("clip").flatMap(CaptureSource.byId).map(s => figures.filter(_.clip.source == s)).filter(_.nonEmpty)
      .getOrElse(figures)
    val base     = q.get("figure").flatMap(n => offered.find(c => c.figure.name == n || c.name == n)).getOrElse(offered.head)
    val captured = withControls(base, q)
    val bpm      = q.get("bpm").flatMap(_.toDoubleOption).orElse(defaultBpm).map(Tempo.clamp).getOrElse(captured.binding.sourceBpm)
    val held     = q.get("count").flatMap(_.toDoubleOption).filter(c => c >= 1 && c < captured.counts + 1)
    SpikeSettings(captured, bpm, held, Some(base), flag(q, "silent"))

  /** The bar of the clip (1-based) at a clip time, counted from the reference's count 1. */
  def barAt(reference: CapturedFigure, clipTime: Double): Int =
    val b = reference.binding
    math.max(1, math.floor((clipTime - b.firstCountAt + 1e-6) / (b.counts * b.secondsPerCount)).toInt + 1)

  /** The query with some keys set (Some) or removed (None); other keys keep their order and values. */
  def updatedQuery(query: String, updates: (String, Option[String])*): String =
    val pairs = query.stripPrefix("?").split("&").toList.filter(_.nonEmpty).map { kv =>
      kv.split("=", 2) match
        case Array(k, v) => decode(k) -> decode(v)
        case arr         => decode(arr(0)) -> ""
    }
    val changes = updates.toMap
    val kept    = pairs.flatMap((k, v) => if changes.contains(k) then changes(k).map(k -> _) else Some(k -> v))
    val keys    = pairs.map(_._1).toSet
    val added   = updates.toList.collect { case (k, Some(v)) if !keys.contains(k) => k -> v }
    (kept ++ added).distinctBy(_._1).map((k, v) => encode(k) + "=" + encode(v)).mkString("&")

  private def encode(s: String): String = scala.scalajs.js.URIUtils.encodeURIComponent(s)

  /** Applies the DSL controls named in the query; values that do not fit the figure or the clip are ignored. */
  def withControls(base: CapturedFigure, q: Map[String, String]): CapturedFigure =
    val onBar = q.get("bar").flatMap(_.toIntOption).flatMap(n => Try(base.onBar(n)).toOption).getOrElse(base)
    val from  = q.get("from").flatMap(_.toIntOption).getOrElse(1)
    val to    = q.get("to").flatMap(_.toIntOption).getOrElse(onBar.counts)
    val range =
      if q.contains("from") || q.contains("to") then Try(onBar.onCounts(from, to)).toOption.getOrElse(onBar) else onBar
    val once  = if flag(q, "once") then range.once else range
    val mirr  = if flag(q, "mirror") then once.mirrored else once
    q.get("phase").flatMap(_.toDoubleOption).fold(mirr)(mirr.phaseShifted)

  /** The animations of the asset that belong to the captured dancers, in the order leader, follower; missing names are left out. */
  def dancerAnimations(captured: CapturedFigure, available: Seq[String]): Seq[String] =
    Seq(salsa.dsl.Dancer.Leader, salsa.dsl.Dancer.Follower).map(captured.clip.animationOf).filter(available.contains)

  /** A short description of the controls for the viewer's info line. */
  def describe(captured: CapturedFigure): String =
    val c     = captured.controls
    val r     = captured.playedCounts
    val parts = List(
      Some(s"counts ${r.first}-${r.last}"),
      Option.when(!c.loop)("once"),
      Option.when(c.mirrored)("mirrored"),
      Option.when(c.phaseOffset != 0.0)("phase +" + counts(c.phaseOffset))
    ).flatten
    parts.mkString(", ")

  /** A count number as written: 1 for 1.0, 0.5 stays 0.5 (the same on the JVM and in Scala.js). */
  def counts(x: Double): String = if x.isWhole then x.toLong.toString else x.toString
