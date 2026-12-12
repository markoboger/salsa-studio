package salsa.engine

import salsa.dsl.Timing
import scala.util.Try

final case class CameraState(position: Vec3, target: Vec3)

/** What survives a page reload (stored in sessionStorage). */
final case class PlaybackState(bpm: Double, beat: Double, timing: Timing, figure: String, camera: Option[CameraState])

object PlaybackState:
  val StorageKey: String = "salsa-studio:playback"
  val Default: PlaybackState = PlaybackState(Tempo.Default, 0, Timing.On1, "", None)

  private def escape(s: String): String =
    s.replace("%", "%25").replace(";", "%3B").replace("=", "%3D")
  private def unescape(s: String): String =
    s.replace("%3D", "=").replace("%3B", ";").replace("%25", "%")

  private def vec(v: Vec3) = s"${v.x},${v.y},${v.z}"

  def encode(s: PlaybackState): String =
    val cam = s.camera.fold("")(c => s"${vec(c.position)},${vec(c.target)}")
    List(
      "v1",
      s"bpm=${s.bpm}",
      s"beat=${s.beat}",
      s"timing=${s.timing}",
      s"figure=${escape(s.figure)}",
      s"cam=${cam}"
    ).mkString(";")

  /** Lenient decoding: unknown or broken input yields None, out-of-range tempo is clamped. */
  def decode(raw: String): Option[PlaybackState] =
    val parts = raw.split(";").toList
    if parts.headOption.contains("v1") then
      val kv = parts.tail.flatMap { p =>
        p.split("=", 2) match
          case Array(k, v) => Some(k -> v)
          case _           => None
      }.toMap
      for
        bpm    <- kv.get("bpm").flatMap(_.toDoubleOption).filter(d => !d.isNaN)
        beat   <- kv.get("beat").flatMap(_.toDoubleOption).filter(d => !d.isNaN && !d.isInfinite)
        timing <- kv.get("timing").flatMap(t => Try(Timing.valueOf(t)).toOption)
      yield
        val figure = kv.get("figure").flatMap(f => Some(unescape(f))).getOrElse("")
        val camera = kv.get("cam").map(_.split(",").toList.flatMap(_.toDoubleOption)).collect {
          case List(a, b, c, d, e, f) => CameraState(Vec3(a, b, c), Vec3(d, e, f))
        }
        PlaybackState(Tempo.clamp(bpm), beat, timing, figure, camera)
    else None
