package salsa.mocap

import salsa.dsl.CapturedFigure
import salsa.engine.Tempo
import salsa.figures.CapturedFigures

/** What the spike viewer shows, read from the page's query string:
  *   figure=NAME   the captured figure (default: the first one in CapturedFigures)
  *   bpm=N         studio tempo (clamped to the studio's range; default: the dancers' own tempo in the video)
  *   count=N       hold the pose of count N (1-based, may be fractional) instead of playing
  */
final case class SpikeSettings(captured: CapturedFigure, bpm: Double, heldCount: Option[Double])

object SpikeSettings:
  def parseQuery(query: String): Map[String, String] =
    query.stripPrefix("?").split("&").toList.filter(_.nonEmpty).flatMap { kv =>
      kv.split("=", 2) match
        case Array(k, v) => Some(decode(k) -> decode(v))
        case Array(k)    => Some(decode(k) -> "")
        case _           => None
    }.toMap

  private def decode(s: String): String = java.net.URLDecoder.decode(s, "UTF-8")

  def fromQuery(query: String, figures: List[CapturedFigure] = CapturedFigures.all): SpikeSettings =
    val q        = parseQuery(query)
    val captured = q.get("figure").flatMap(n => figures.find(c => c.figure.name == n || c.name == n)).getOrElse(figures.head)
    val bpm      = q.get("bpm").flatMap(_.toDoubleOption).map(Tempo.clamp).getOrElse(captured.binding.sourceBpm)
    val held     = q.get("count").flatMap(_.toDoubleOption).filter(c => c >= 1 && c < captured.counts + 1)
    SpikeSettings(captured, bpm, held)

  /** The animations of the asset that belong to the captured dancers, in the order leader, follower; missing names are left out. */
  def dancerAnimations(captured: CapturedFigure, available: Seq[String]): Seq[String] =
    Seq(salsa.dsl.Dancer.Leader, salsa.dsl.Dancer.Follower).map(captured.clip.animationOf).filter(available.contains)
