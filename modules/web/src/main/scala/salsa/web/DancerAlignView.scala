package salsa.web

import org.scalajs.dom
import salsa.dsl.{Dancer, Vec2}
import salsa.engine.{AlignDirection, DancerAlignGizmo, FootprintLayer}
import salsa.engine.DancerAlignGizmo.{DancerGizmoPose, GizmoHit}
import salsa.web.three.{BufferGeometry, Group, Material, Mesh, OrbitControls, PerspectiveCamera, Scene, Vector3}
import scala.scalajs.js
import scala.scalajs.js.annotation.*

private object AlignThree:
  @js.native
  @JSImport("three", "Vector2")
  class Vector2(var x: Double, var y: Double) extends js.Object

  @js.native
  @JSImport("three", "Shape")
  class Shape() extends js.Object:
    def moveTo(x: Double, y: Double): Shape = js.native
    def lineTo(x: Double, y: Double): Shape = js.native
    def closePath(): Shape = js.native

  @js.native
  @JSImport("three", "ShapeGeometry")
  class ShapeGeometry(shapes: Shape, curveSegments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "RingGeometry")
  class RingGeometry(innerRadius: Double, outerRadius: Double, thetaSegments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "MeshBasicMaterial")
  class MeshBasicMaterial(parameters: js.Object) extends Material

  @js.native
  @JSImport("three", "Plane")
  class Plane(normal: Vector3, constant: Double) extends js.Object

  @js.native
  @JSImport("three", "Ray")
  class Ray() extends js.Object:
    def intersectPlane(plane: Plane, target: Vector3): Vector3 = js.native

  @js.native
  @JSImport("three", "Raycaster")
  class Raycaster() extends js.Object:
    val ray: Ray = js.native
    def setFromCamera(coords: Vector2, camera: PerspectiveCamera): Unit = js.native

/** Renders the per-dancer floor alignment gizmo (a coloured floor ring around each captured dancer with four
  * directional arrows: forward, backward, left, right) while Edit mode is active on a video capture.
  */
final class DancerAlignView(parent: Scene):
  import AlignThree.*
  import DancerAlignGizmo.*

  private val BaseY       = FootprintLayer.Height + 0.0008
  private val Lift        = 0.0003
  private val DarkOutline = 0x0b1020
  private val Highlight   = 0xfef08a

  val root: Group = Group()
  root.name = "DancerAlignGizmo"
  root.visible = false
  parent.add(root)

  private var poses: Vector[DancerGizmoPose] = Vector.empty
  private var lastKey: Any = null

  def currentPoses: Vector[DancerGizmoPose] = if root.visible then poses else Vector.empty

  private def material(color: Int, opacity: Double): MeshBasicMaterial =
    MeshBasicMaterial(js.Dynamic.literal(
      color = color,
      transparent = true,
      opacity = opacity,
      side = 2, // DoubleSide
      depthWrite = false,
      polygonOffset = true,
      polygonOffsetFactor = -3,
      polygonOffsetUnits = -3
    ))

  private def flat(geo: BufferGeometry, mat: Material, y: Double, order: Int): Mesh =
    val m = Mesh(geo, mat)
    m.rotation.x = -math.Pi / 2
    m.position.y = y
    m.asInstanceOf[js.Dynamic].renderOrder = order
    m

  /** Converts dancer-local floor points (x = left, z = forward) into a Three.js Shape laid flat via rotation.x = -pi/2. */
  private def polygon(pts: Seq[Vec2]): Shape =
    val s = Shape()
    pts.headOption.foreach(p => s.moveTo(p.x, -p.z))
    pts.drop(1).foreach(p => s.lineTo(p.x, -p.z))
    s.closePath()
    s

  /** Builds an arrow polygon pointing along dir.localUnit in dancer-local floor coordinates. */
  private def arrowShape(dir: AlignDirection, pad: Double): ShapeGeometry =
    val u  = dir.localUnit
    val p  = Vec2(-u.z, u.x) // perpendicular in floor plane
    val r0 = ArrowStartRadius - pad
    val r1 = ArrowTipRadius - ArrowHeadLength - pad * 0.4
    val r2 = ArrowTipRadius + pad * 1.3
    val sw = ArrowShaftHalfWidth + pad
    val hw = ArrowHeadHalfWidth + pad * 1.2
    val pts = Vector(
      u * r0 - p * sw,
      u * r1 - p * sw,
      u * r1 - p * hw,
      u * r2,
      u * r1 + p * hw,
      u * r1 + p * sw,
      u * r0 + p * sw
    )
    ShapeGeometry(polygon(pts), 1)

  private val ringOutlineGeo = RingGeometry(RingRadius - RingHalfWidth - 0.007, RingRadius + RingHalfWidth + 0.007, 64)
  private val ringFillGeo    = RingGeometry(RingRadius - RingHalfWidth, RingRadius + RingHalfWidth, 64)
  private val arrowOutlines  = AlignDirection.values.map(d => d -> arrowShape(d, 0.007)).toMap
  private val arrowFills     = AlignDirection.values.map(d => d -> arrowShape(d, 0.0)).toMap

  private def buildDancerGizmo(pose: DancerGizmoPose, hovered: Option[GizmoHit], active: Option[GizmoHit]): Group =
    val g = Group()
    g.name = "DancerAlign_" + pose.dancer.toString
    g.position.set(pose.center.x, BaseY, pose.center.z)
    g.rotation.y = pose.yaw

    val baseColor = colorOf(pose.dancer)
    val ringActive = active.contains(GizmoHit.Ring(pose.dancer))
    val ringHover  = hovered.contains(GizmoHit.Ring(pose.dancer))
    val ringColor  = if ringActive || ringHover then Highlight else baseColor
    val ringAlpha  = if ringActive then 0.98 else if ringHover then 0.92 else 0.72

    g.add(flat(ringOutlineGeo, material(DarkOutline, 0.65), 0.0, 24))
    g.add(flat(ringFillGeo, material(ringColor, ringAlpha), Lift, 25))

    for dir <- AlignDirection.values do
      val hit   = GizmoHit.Arrow(pose.dancer, dir)
      val isAct = active.contains(hit)
      val isHov = hovered.contains(hit)
      val col   = if isAct || isHov then Highlight else baseColor
      val alpha = if isAct then 0.99 else if isHov then 0.95 else 0.88
      g.add(flat(arrowOutlines(dir), material(DarkOutline, 0.78), 2 * Lift, 26))
      g.add(flat(arrowFills(dir), material(col, alpha), 3 * Lift, 27))
    g

  def update(nextPoses: Vector[DancerGizmoPose], visible: Boolean, hovered: Option[GizmoHit], active: Option[GizmoHit]): Unit =
    if !visible || nextPoses.isEmpty then
      hide()
    else
      root.visible = true
      poses = nextPoses
      val key = (nextPoses, hovered, active)
      if key != lastKey then
        lastKey = key
        root.asInstanceOf[js.Dynamic].clear()
        nextPoses.foreach(p => root.add(buildDancerGizmo(p, hovered, active)))

  def hide(): Unit =
    root.visible = false
    poses = Vector.empty
    if lastKey != null then
      lastKey = null
      root.asInstanceOf[js.Dynamic].clear()

/** Interactive floor controller for the Leader/Follower alignment gizmo:
  *  - Click any of the 4 floor arrows to nudge that dancer (5 cm; Shift = 1 cm) in that direction.
  *  - Drag any of the 4 floor arrows to slide that dancer smoothly along that arrow's axis.
  *  - Drag the floor ring itself to move that dancer freely in 2D (dx, dz) on the floor.
  * Captures events before FootprintEditor and OrbitControls whenever the pointer hits a gizmo arrow or ring.
  */
final class DancerAlignEditor(
    canvas: dom.HTMLCanvasElement,
    camera: PerspectiveCamera,
    controls: OrbitControls,
    view: DancerAlignView,
    editMode: () => Boolean,
    captureActive: () => Boolean,
    beforeEdit: () => Unit,
    shiftBy: (Dancer, Vec2) => Unit,
    onSelectDancer: Dancer => Unit = _ => ()
):
  import AlignThree.*
  import DancerAlignGizmo.*

  private final case class Drag(
      hit: GizmoHit,
      dancerYaw: Double,
      lastFloor: Vec2,
      startClientX: Double,
      startClientY: Double,
      moved: Boolean,
      pointerId: Double
  )

  private var drag: Option[Drag]         = None
  private var hoverHit: Option[GizmoHit] = None

  def hovered: Option[GizmoHit] = hoverHit
  def active: Option[GizmoHit]  = drag.map(_.hit)

  private val raycaster = Raycaster()
  private val floor     = Plane(Vector3(0, 1, 0), 0)

  def floorPoint(clientX: Double, clientY: Double): Option[Vec2] =
    val r   = canvas.getBoundingClientRect()
    val ndc = Vector2((clientX - r.left) / r.width * 2 - 1, -(clientY - r.top) / r.height * 2 + 1)
    raycaster.setFromCamera(ndc, camera)
    val hit = raycaster.ray.intersectPlane(floor, Vector3(0, 0, 0))
    Option(hit).filter(h => !js.isUndefined(h)).map(h => Vec2(h.x, h.z))

  private def onCanvas(e: dom.Event): Boolean = e.target.isInstanceOf[dom.HTMLCanvasElement] && (e.target eq canvas)
  private def enabledNow: Boolean             = editMode() && captureActive() && view.currentPoses.nonEmpty

  private def swallow(e: dom.Event): Unit =
    e.preventDefault()
    e.stopImmediatePropagation()

  private val captureOpts = js.Dynamic.literal(capture = true, passive = false).asInstanceOf[dom.EventListenerOptions]
  private def listen[E <: dom.Event](tpe: String)(f: E => Unit): Unit =
    dom.window.addEventListener(tpe, (e: E) => f(e), captureOpts)

  listen[dom.PointerEvent]("pointerdown") { e =>
    if enabledNow && onCanvas(e) then
      floorPoint(e.clientX, e.clientY).foreach { p =>
        DancerAlignGizmo.pick(view.currentPoses, p).foreach { hit =>
          val yaw = view.currentPoses.find(_.dancer == hit.dancer).map(_.yaw).getOrElse(0.0)
          beforeEdit()
          onSelectDancer(hit.dancer)
          drag = Some(Drag(hit, yaw, p, e.clientX, e.clientY, moved = false, pointerId = e.pointerId))
          controls.asInstanceOf[js.Dynamic].enabled = false
          try canvas.setPointerCapture(e.pointerId) catch case _: Throwable => ()
          canvas.style.cursor = "grabbing"
          swallow(e)
        }
      }
  }

  listen[dom.PointerEvent]("pointermove") { e =>
    drag match
      case Some(d) if d.pointerId == e.pointerId =>
        floorPoint(e.clientX, e.clientY).foreach { p =>
          val isMoved = d.moved || math.hypot(e.clientX - d.startClientX, e.clientY - d.startClientY) >= 5.0
          if isMoved then
            val rawDelta = p - d.lastFloor
            val step = d.hit match
              case GizmoHit.Arrow(_, dir) => DancerAlignGizmo.projectAlongArrow(dir, d.dancerYaw, rawDelta)
              case GizmoHit.Ring(_)       => rawDelta
            if step.length > 1e-6 then shiftBy(d.hit.dancer, step)
            drag = Some(d.copy(lastFloor = p, moved = true))
        }
        swallow(e)
      case Some(_) => ()
      case None =>
        if enabledNow && onCanvas(e) then
          val h = floorPoint(e.clientX, e.clientY).flatMap(p => DancerAlignGizmo.pick(view.currentPoses, p))
          hoverHit = h
          h.foreach {
            case GizmoHit.Arrow(_, _) => canvas.style.cursor = "pointer"
            case GizmoHit.Ring(_)     => canvas.style.cursor = "grab"
          }
        else if hoverHit.isDefined then
          hoverHit = None
  }

  private def finish(e: dom.PointerEvent, cancelled: Boolean): Unit =
    drag.filter(_.pointerId == e.pointerId).foreach { d =>
      drag = None
      controls.asInstanceOf[js.Dynamic].enabled = true
      try canvas.releasePointerCapture(e.pointerId) catch case _: Throwable => ()
      if !cancelled && !d.moved then
        d.hit match
          case GizmoHit.Arrow(dancer, dir) =>
            val dist = if e.shiftKey then FineNudgeStepMeters else NudgeStepMeters
            shiftBy(dancer, dir.worldUnit(d.dancerYaw) * dist)
          case GizmoHit.Ring(_) => ()
      canvas.style.cursor = if editMode() then "grab" else ""
      swallow(e)
    }

  listen[dom.PointerEvent]("pointerup")(e => finish(e, cancelled = false))
  listen[dom.PointerEvent]("pointercancel")(e => finish(e, cancelled = true))

