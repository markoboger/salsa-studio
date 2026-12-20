package salsa.engine

import salsa.dsl.{Dancer, Foot, Vec2}

/** The four floor-plane directions of the per-dancer alignment gizmo, in the dancer's own facing frame
  * (x = dancer's left, z = forward, matching salsa.dsl.Vec2).
  */
enum AlignDirection(val id: String, val label: String, val localUnit: Vec2):
  case Forward  extends AlignDirection("forward", "Forward", Vec2(0, 1))
  case Backward extends AlignDirection("backward", "Backward", Vec2(0, -1))
  case Left     extends AlignDirection("left", "Left", Vec2(1, 0))
  case Right    extends AlignDirection("right", "Right", Vec2(-1, 0))

  /** Unit vector on the world floor (x, z) for a dancer facing dancerYaw. */
  def worldUnit(dancerYaw: Double): Vec2 = localUnit.rotated(dancerYaw)

object AlignDirection:
  def parse(s: String): Option[AlignDirection] =
    values.find(_.id.equalsIgnoreCase(s.trim))

/** World-floor translation (dx, dz in metres) applied uniformly to a captured dancer's 3D figure AND all of that
  * dancer's footprints, pivot arcs, and floor markers.
  */
final case class DancerShift(dx: Double = 0.0, dz: Double = 0.0):
  def isZero: Boolean = math.abs(dx) < 1e-6 && math.abs(dz) < 1e-6

  def +(delta: Vec2): DancerShift =
    DancerShift(DancerAlignmentCodec.round(dx + delta.x), DancerAlignmentCodec.round(dz + delta.z))

  def translate(ddx: Double, ddz: Double): DancerShift = this + Vec2(ddx, ddz)

  /** Nudges the dancer along one of the four gizmo directions relative to dancerYaw. */
  def nudge(dir: AlignDirection, dancerYaw: Double, stepMeters: Double = DancerAlignGizmo.NudgeStepMeters): DancerShift =
    this + dir.worldUnit(dancerYaw) * stepMeters

  def applyTo(p: Vec2): Vec2 = Vec2(p.x + dx, p.z + dz)

  def applyTo(m: SoleMark): SoleMark = m.copy(center = applyTo(m.center))

  def applyTo(fp: Footprint): Footprint = fp.copy(center = applyTo(fp.center))

  /** Local position offset inside CaptureStage.root (which mirrors via scale.x = -1 when mirrored). */
  def localOffsetForStage(mirrored: Boolean): Vec2 =
    Vec2(if mirrored then -dx else dx, dz)

object DancerShift:
  val Zero: DancerShift = DancerShift(0.0, 0.0)

/** Independent floor alignment shifts for Leader and Follower in one captured figure. */
final case class CaptureAlignment(
    leader: DancerShift = DancerShift.Zero,
    follower: DancerShift = DancerShift.Zero
):
  def of(d: Dancer): DancerShift = if d == Dancer.Leader then leader else follower

  def withDancer(d: Dancer, s: DancerShift): CaptureAlignment =
    val clean = if s.isZero then DancerShift.Zero else s
    if d == Dancer.Leader then copy(leader = clean) else copy(follower = clean)

  def update(d: Dancer)(f: DancerShift => DancerShift): CaptureAlignment =
    withDancer(d, f(of(d)))

  def reset(d: Dancer): CaptureAlignment = withDancer(d, DancerShift.Zero)

  def isZero: Boolean = leader.isZero && follower.isZero

  def applyTo(soles: Map[(Dancer, Foot), SoleMark]): Map[(Dancer, Foot), SoleMark] =
    if isZero then soles
    else soles.map { case ((d, f), sm) => (d, f) -> of(d).applyTo(sm) }

  def applyTo(fp: Footprint): Footprint = of(fp.dancer).applyTo(fp)

object CaptureAlignment:
  val Zero: CaptureAlignment = CaptureAlignment()

/** Per-figure collection of Leader/Follower capture alignments (stored as structured JSON in localStorage). */
final case class DancerAlignments(byFigure: Map[String, CaptureAlignment] = Map.empty):
  def forFigure(figure: String): CaptureAlignment = byFigure.getOrElse(figure, CaptureAlignment.Zero)

  def withFigure(figure: String, a: CaptureAlignment): DancerAlignments =
    if a.isZero then copy(byFigure = byFigure - figure)
    else copy(byFigure = byFigure.updated(figure, a))

  def update(figure: String, dancer: Dancer)(f: DancerShift => DancerShift): DancerAlignments =
    withFigure(figure, forFigure(figure).update(dancer)(f))

  def resetDancer(figure: String, dancer: Dancer): DancerAlignments =
    withFigure(figure, forFigure(figure).reset(dancer))

  def resetFigure(figure: String): DancerAlignments =
    copy(byFigure = byFigure - figure)

  def isEmpty: Boolean = byFigure.isEmpty

object DancerAlignments:
  val Empty: DancerAlignments = DancerAlignments()

/** Versioned JSON codec for per-capture Leader/Follower floor alignments (stored in localStorage, never code export). */
object DancerAlignmentCodec:
  val StorageKey: String = "salsa-studio.capture-dancer-alignment.v1"
  val Format: String     = "salsa-studio/capture-dancer-alignment"
  val Version: Int       = 1

  def round(v: Double): Double =
    val r = math.rint(v * 10000.0) / 10000.0
    if math.abs(r) < 1e-9 then 0.0 else r

  private def encodeShift(s: DancerShift): Json =
    Json.Obj(Vector("dx" -> Json.Num(round(s.dx)), "dz" -> Json.Num(round(s.dz))))

  private def decodeShift(j: Json): DancerShift =
    val dx = j.field("dx").flatMap(_.num).getOrElse(0.0)
    val dz = j.field("dz").flatMap(_.num).getOrElse(0.0)
    val s  = DancerShift(round(dx), round(dz))
    if s.isZero then DancerShift.Zero else s

  def encode(alignments: DancerAlignments): String =
    val entries = alignments.byFigure.toVector
      .filterNot(_._2.isZero)
      .sortBy(_._1)
      .map { (fig, a) =>
        fig -> Json.Obj(Vector(
          "leader"   -> encodeShift(a.leader),
          "follower" -> encodeShift(a.follower)
        ))
      }
    Json.Obj(Vector(
      "format"  -> Json.Str(Format),
      "version" -> Json.Num(Version),
      "figures" -> Json.Obj(entries)
    )).render

  def decode(text: String): Either[String, DancerAlignments] =
    Json.parse(text).flatMap { root =>
      val fmt = root.field("format").flatMap(_.str)
      val ver = root.field("version").flatMap(_.num).map(_.toInt)
      if !fmt.contains(Format) then Left("unexpected format: " + fmt.getOrElse("missing"))
      else if !ver.contains(Version) then Left("unsupported version: " + ver.getOrElse(-1))
      else
        root.field("figures") match
          case Some(Json.Obj(fields)) =>
            val map = fields.flatMap { (fig, v) =>
              val leader   = v.field("leader").map(decodeShift).getOrElse(DancerShift.Zero)
              val follower = v.field("follower").map(decodeShift).getOrElse(DancerShift.Zero)
              val ca       = CaptureAlignment(leader, follower)
              if ca.isZero then None else Some(fig -> ca)
            }.toMap
            Right(DancerAlignments(map))
          case _ => Right(DancerAlignments.Empty)
    }

/** Pure floor geometry and hit-testing for the per-dancer alignment gizmo:
  * a floor ring around the dancer's centre with four directional arrows (forward, backward, left, right).
  */
object DancerAlignGizmo:
  val RingRadius: Double          = 0.50
  val RingHalfWidth: Double       = 0.012
  val RingHitTolerance: Double    = 0.075
  val ArrowStartRadius: Double    = 0.53
  val ArrowTipRadius: Double      = 0.74
  val ArrowShaftHalfWidth: Double = 0.016
  val ArrowHeadLength: Double     = 0.085
  val ArrowHeadHalfWidth: Double  = 0.048
  val NudgeStepMeters: Double     = 0.05
  val FineNudgeStepMeters: Double = 0.01

  val LeaderColor: Int   = 0x38bdf8
  val FollowerColor: Int = 0xfb7185

  def colorOf(d: Dancer): Int = if d == Dancer.Leader then LeaderColor else FollowerColor

  final case class DancerGizmoPose(dancer: Dancer, center: Vec2, yaw: Double)

  enum GizmoHit:
    case Arrow(target: Dancer, direction: AlignDirection)
    case Ring(target: Dancer)

    def dancer: Dancer = this match
      case Arrow(d, _) => d
      case Ring(d)     => d

  /** Midpoint of one of the four floor arrows in world coordinates. */
  def arrowCenter(pose: DancerGizmoPose, dir: AlignDirection): Vec2 =
    val r = (ArrowStartRadius + ArrowTipRadius) / 2.0
    pose.center + dir.worldUnit(pose.yaw) * r

  /** Tip of one of the four floor arrows in world coordinates. */
  def arrowTip(pose: DancerGizmoPose, dir: AlignDirection): Vec2 =
    pose.center + dir.worldUnit(pose.yaw) * ArrowTipRadius

  /** A point on the floor ring (offset by angleOffset radians from forward; default 45 deg between Forward and Left). */
  def ringPoint(pose: DancerGizmoPose, angleOffset: Double = math.Pi / 4.0): Vec2 =
    val a = pose.yaw + angleOffset
    pose.center + Vec2(math.sin(a) * RingRadius, math.cos(a) * RingRadius)

  /** Projects a free 2D floor drag delta onto an arrow's axis so dragging an arrow slides strictly along that direction. */
  def projectAlongArrow(dir: AlignDirection, dancerYaw: Double, delta: Vec2): Vec2 =
    val u = dir.worldUnit(dancerYaw)
    val s = delta.x * u.x + delta.z * u.z
    u * s

  /** Picks which gizmo part (if any) lies under a world floor point. Arrows take priority over rings. */
  def pick(poses: Seq[DancerGizmoPose], floorPoint: Vec2): Option[GizmoHit] =
    val arrowHits = for
      pose <- poses
      dir  <- AlignDirection.values
      rel   = floorPoint - pose.center
      u     = dir.worldUnit(pose.yaw)
      along = rel.x * u.x + rel.z * u.z
      across = math.abs(rel.x * (-u.z) + rel.z * u.x)
      if along >= RingRadius - 0.01 && along <= ArrowTipRadius + 0.045 && across <= ArrowHeadHalfWidth + 0.035
    yield
      val dist = (floorPoint - arrowCenter(pose, dir)).length
      (dist, GizmoHit.Arrow(pose.dancer, dir))

    arrowHits.minByOption(_._1).map(_._2).orElse {
      val ringHits = for
        pose <- poses
        dist  = (floorPoint - pose.center).length
        err   = math.abs(dist - RingRadius)
        if err <= RingHitTolerance
      yield (err, GizmoHit.Ring(pose.dancer))
      ringHits.minByOption(_._1).map(_._2)
    }


/** The Edit-HUD on/off switch of the alignment gizmo: OFF by default and on every entry into Edit mode, so the
  * footprints stay unobstructed. The switch only shows/hides and enables the gizmo handles; the stored alignment
  * offsets stay applied to the dancers and footprints either way.
  */
final case class AlignGizmoToggle(on: Boolean = AlignGizmoToggle.DefaultOn):
  def toggled: AlignGizmoToggle = copy(on = !on)
  /** Entering (or leaving) Edit mode always switches the gizmo off. */
  def onEditModeChange: AlignGizmoToggle = AlignGizmoToggle.Off
  /** The gizmo is drawn and hit-tested only in Edit mode, on a capture, with the switch on. */
  def gizmoActive(editMode: Boolean, captureActive: Boolean): Boolean = on && editMode && captureActive
  /** The alignment offsets applied to the scene do not depend on the switch. */
  def appliedAlignment(a: CaptureAlignment): CaptureAlignment = a

object AlignGizmoToggle:
  val DefaultOn: Boolean = false
  val Off: AlignGizmoToggle = AlignGizmoToggle(false)

/** Where the Leader/Follower alignment applies: every video capture and the video-driven BasicStep (SMPL-X DSL bodies
  * driven by the GVHMR cycle). The video-driven BasicStep keeps its own stored key so it never mixes with the GVHMR
  * BasicStep capture take of the same name.
  */
object DancerAlignSupport:
  val VideoDrivenSuffix: String = " (video-driven)"
  def supported(captureActive: Boolean, videoDriven: Boolean): Boolean = captureActive || videoDriven
  def storageKey(figure: String, captureActive: Boolean, videoDriven: Boolean): Option[String] =
    if captureActive then Some(figure)
    else if videoDriven then Some(figure + VideoDrivenSuffix)
    else None
  def alignmentOf(all: DancerAlignments, figure: String, captureActive: Boolean, videoDriven: Boolean): CaptureAlignment =
    storageKey(figure, captureActive, videoDriven).fold(CaptureAlignment.Zero)(all.forFigure)

/** The Pivot arc arrows and their progress indicator are floor marks like the footprints: depth-tested (no overlay),
  * so the dancers' legs are drawn in front of them.
  */
object PivotArcLayer:
  val Overlay: Boolean   = false
  def depthTest: Boolean = !Overlay && FootprintLayer.DepthTest
