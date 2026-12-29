package salsa.engine

import salsa.dsl.{CoordinationTravel, HandHold, HandPlane, HandPlanes, Position, Timing}
import scala.util.Try

final case class CameraState(position: Vec3, target: Vec3)

/** What survives a page reload (stored in sessionStorage). */
final case class PlaybackState(
    bpm: Double,
    beat: Double,
    timing: Timing,
    figure: String,
    camera: Option[CameraState],
    /** A static position shown instead of the figure; None plays the figure. */
    position: Option[Position] = None,
    /** Which mannequins are shown. */
    visibility: DancerVisibility = DancerVisibility.Default,
    /** Hand-plane levels chosen in the UI for the left and right hand (None = auto). */
    planes: HandPlanes = HandPlanes.Auto,
    /** Heel state of each foot of each dancer (default flat). */
    heels: CoupleHeels = CoupleHeels.Flat,
    /** The hold chosen in the "Handhaltung" dropdown (selection only). */
    handHold: HandHold = HandHoldChoice.Default,
    /** The direction chosen in the "Richtung" dropdown (Koordination: in place, Adelante, Atras). */
    travel: CoordinationTravel = TravelChoice.Default,
    /** The Figur option (FigureTree), e.g. the Damenrechtsdrehung. */
    variant: FigureVariant = FigureTree.DefaultVariant,
    /** The body model (mannequins or a capture GLB) and the capture controls; the default keeps the mannequins. */
    capture: CaptureSettings = CaptureSettings.Default,
    /** The selected camera preset (Free when manually orbited). */
    cameraPreset: CameraPreset = CameraPreset.Free
)

object PlaybackState:
  /** Versioned (v4, 2026-12-27): every page load (also a hard reload) starts with Body = PromptHMR. Older keys are
    * dropped; the state under this key still restores clip, beat, camera etc., but never the Body.
    */
  val StorageKey: String = "salsa-studio:playback:v4"
  val LegacyStorageKeys: List[String] =
    List("salsa-studio:playback", "salsa-studio:playback:v2", "salsa-studio:playback:v3")
  val Default: PlaybackState = PlaybackState(Tempo.Default, 0, Timing.On1, "", None)

  /** The Body of a fresh start (no state stored under StorageKey): PromptHMR (Clothed, Capture). */
  val StartupBody: BodyModel = BodyModel.PromptHmrClothedCapture

  /** The playback state a page load starts from: the state stored under StorageKey if it decodes (clip, beat,
    * camera, ...), otherwise a fresh start; in both cases with Body = StartupBody (PromptHMR). A Body chosen
    * earlier in the tab (e.g. FlowHMR) is not restored by a reload. `stored` is the raw sessionStorage value
    * under StorageKey. A URL parameter cm/body can still pick another Body afterwards.
    */
  def startup(stored: Option[String]): PlaybackState =
    val base = stored.flatMap(decode).getOrElse(Default)
    base.copy(capture = base.capture.withModel(StartupBody))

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
    ).++(s.position.map(p => s"pos=${p}"))
      .++(Option.when(s.visibility != DancerVisibility.Default)(s"vis=${s.visibility}"))
      .++(s.planes.left.map(p => s"pl=$p"))
      .++(s.planes.right.map(p => s"pr=$p"))
      .++(Option.when(s.heels.leader.left != HeelState.Flat)(s"hll=${s.heels.leader.left}"))
      .++(Option.when(s.heels.leader.right != HeelState.Flat)(s"hlr=${s.heels.leader.right}"))
      .++(Option.when(s.heels.follower.left != HeelState.Flat)(s"hfl=${s.heels.follower.left}"))
      .++(Option.when(s.heels.follower.right != HeelState.Flat)(s"hfr=${s.heels.follower.right}"))
      .++(Option.when(s.handHold != HandHoldChoice.Default)(s"hh=${HandHoldChoice.value(s.handHold)}"))
      .++(Option.when(s.travel != TravelChoice.Default)(s"tr=${TravelChoice.value(s.travel)}"))
      .++(Option.when(s.variant != FigureTree.DefaultVariant)(s"fv=${FigureTree.value(s.variant)}"))
      .++(CaptureSettings.encodeParts(s.capture))
      .++(Option.when(s.cameraPreset != CameraPreset.Free)(s"camPreset=${s.cameraPreset}"))
      .mkString(";")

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
        val position = kv.get("pos").flatMap(p => Try(Position.valueOf(p)).toOption)
        val visibility = kv.get("vis").flatMap(DancerVisibility.parse).getOrElse(DancerVisibility.Default)
        def plane(k: String) = kv.get(k).flatMap(v => Try(HandPlane.valueOf(v)).toOption)
        PlaybackState(Tempo.clamp(bpm), beat, timing, figure, camera, position, visibility,
          HandPlanes(plane("pl"), plane("pr")),
          { def heel(k: String) = kv.get(k).flatMap(HeelState.parse).getOrElse(HeelState.Flat)
            CoupleHeels(FootHeels(heel("hll"), heel("hlr")), FootHeels(heel("hfl"), heel("hfr"))) },
          kv.get("hh").flatMap(HandHoldChoice.parse).getOrElse(HandHoldChoice.Default),
          kv.get("tr").flatMap(TravelChoice.parse).getOrElse(TravelChoice.Default),
          kv.get("fv").flatMap(FigureTree.parse).getOrElse(FigureTree.DefaultVariant),
          CaptureSettings.decodeParts(kv),
          kv.get("camPreset").flatMap(CameraPreset.parse).getOrElse(CameraPreset.Free) )
    else None
