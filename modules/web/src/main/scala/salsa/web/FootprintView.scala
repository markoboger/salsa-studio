package salsa.web

import org.scalajs.dom
import salsa.dsl.{Dancer, Foot, FootContact, Vec2}
import salsa.engine.{PivotArc, PivotArcLayer, Footprint, FootprintColors, FootprintEdits, FootprintGlow, FootprintKey, FootprintLayer, FootprintShape, FootprintStatus, FootprintStyle, Footprints, KeyValueFootprintEditStore, ShoeOutline}
import salsa.web.three.{BufferGeometry, Group, Material, Mesh, OrbitControls, PerspectiveCamera, PlaneGeometry, Vector3}
import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.annotation.*

/** Three.js pieces only the footprints need (kept here, not in three/Three.scala). */
private object FootprintThree:
  @js.native
  @JSImport("three", "Vector2")
  class Vector2(var x: Double, var y: Double) extends js.Object

  @js.native
  @JSImport("three", "Shape")
  class Shape() extends js.Object:
    def moveTo(x: Double, y: Double): Shape = js.native
    def splineThru(points: js.Array[Vector2]): Shape = js.native
    def lineTo(x: Double, y: Double): Shape = js.native
    def closePath(): Shape = js.native
    def absellipse(x: Double, y: Double, xRadius: Double, yRadius: Double, startAngle: Double, endAngle: Double, clockwise: Boolean, rotation: Double): Shape = js.native

  @js.native
  @JSImport("three", "ShapeGeometry")
  class ShapeGeometry(shapes: Shape, curveSegments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "RingGeometry")
  class RingGeometry(innerRadius: Double, outerRadius: Double, thetaSegments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "CircleGeometry")
  class CircleGeometry(radius: Double, segments: Int) extends BufferGeometry

  @js.native
  @JSImport("three", "MeshBasicMaterial")
  class MeshBasicMaterial(parameters: js.Object) extends Material

  @js.native
  @JSImport("three", "CanvasTexture")
  class CanvasTexture(canvas: dom.HTMLCanvasElement) extends js.Object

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

/** Draws the footprints (engine Footprints) as flat 2D marks on the floor: leader blue, follower red; planned steps
  * strong, danced (completed) steps faded. Left and right shoeprints are mirrored (ShoeOutline): the follower's a ladies'
  * dance shoe (narrow, pointed toe, small separate heel tip), the leader's a men's dance shoe (broader, separate block heel).
  *  - Step (whole foot): sole and heel filled.
  *  - Tap (ball only): only the ball strip of the sole filled, the rest of the shoeprint a faint ghost.
  *  - Tipp (toe only): only the front tip of the sole filled, the rest a faint ghost.
  * Each foot has a flat label beside it (outer side) with the count(s) and the foot ("1 L", "2·7 R"), turned each frame so it
  * reads from the camera. All marks lie just above the floor (FootprintLayer.Height, no 3D height), depth-tested with
  * polygonOffset and without depth writes: the mannequins' feet and bodies are drawn over them, so the dancers stand on
  * their prints. Both dancers' footprints are shown, also when a dancer is hidden (a hidden mannequin is not drawn).
  * Opacity is the footprint's strength (Footprints): the next step strongest, later steps fading, danced steps faint.
  */
final class FootprintView(parent: Group):
  import FootprintThree.*

  private val Height = FootprintLayer.Height // just above the parquet (y = 0), below the shoe soles
  private val Lift   = FootprintLayer.Lift   // the filled contact part above its ghost
  /** Per dancer and foot (FootprintColors): leader left teal-blue, right blue; follower left red, right lilac-red. */
  private def color(d: Dancer, f: Foot): Int = FootprintColors.of(d, f)

  val root: Group = Group()
  parent.add(root)
  private val pivotRoot: Group = Group()
  parent.add(pivotRoot)
  private val labelGroups = mutable.ArrayBuffer.empty[Group]
  private val pivotLabelGroups = mutable.ArrayBuffer.empty[Group]
  private var basePrints: Vector[Footprint] = Vector.empty
  private var lastEditMode: Boolean = false
  private var lastActive: Option[Seq[FootprintKey]] = None
  private var lastHandles: Set[FootprintKey] = Set.empty
  private var lastGlowOn: FootprintGlow = FootprintGlow.Default
  private var shown: Vector[Footprint] = Vector.empty
  private var shownKey: Any = null
  private var shownPivotArcs: Vector[PivotArc] = Vector.empty
  private var shownStationaryKey: Any = null
  private val pivotProgressGroups = mutable.ArrayBuffer.empty[Group]

  private def side(f: Foot): Double = if f == Foot.Left then 1.0 else -1.0

  // ---------- shoeprint outlines (engine ShoeOutline: x across, + = the dancer's left; z along, + = toe) ----------
  private def polygon(points: Vector[Vec2]): Shape =
    val sh = Shape()
    sh.moveTo(points.head.x, points.head.z)
    points.tail.foreach(p => sh.lineTo(p.x, p.z))
    sh.closePath()
    sh

  private val geometries = mutable.Map.empty[(ShoeOutline.Part, Dancer, Foot), BufferGeometry]
  private def geometry(part: ShoeOutline.Part, d: Dancer, f: Foot): BufferGeometry =
    geometries.getOrElseUpdate((part, d, f), ShapeGeometry(polygon(ShoeOutline.outline(d, f, part, 32)), 1))

  private val materials = mutable.Map.empty[(Int, Double, Boolean), Material]
  /** The prints: depth-tested (the mannequins' feet and bodies are drawn over them), no depth writes, pulled towards the
    * camera by polygonOffset so they never z-fight with the floor (FootprintLayer). overlay: the edit affordances (handle,
    * halo) ignore depth, so they are always visible and grabbable.
    */
  private def material(c: Int, opacity: Double, overlay: Boolean = false): Material =
    materials.getOrElseUpdate((c, opacity, overlay), MeshBasicMaterial(js.Dynamic.literal(
      color = c, transparent = true, opacity = opacity, depthWrite = FootprintLayer.DepthWrite,
      depthTest = if overlay then false else FootprintLayer.DepthTest, side = 2, toneMapped = false,
      polygonOffset = true, polygonOffsetFactor = FootprintLayer.PolygonOffsetFactor, polygonOffsetUnits = FootprintLayer.PolygonOffsetUnits)))

  private lazy val haloGeometry: BufferGeometry = RingGeometry(0.86, 1.0, 48)
  /** The rotation handle (Footprints.handlePosition): a ball with a dark rim on a thin stem from the toe tip. */
  private lazy val handleBall: BufferGeometry = CircleGeometry(0.019, 32)
  private lazy val handleRim: BufferGeometry  = RingGeometry(0.019, 0.025, 32)
  private lazy val handleStem: BufferGeometry = PlaneGeometry(0.006, Footprints.HandleGap - 0.012)

  /** Render order (FootprintLayer): among the transparent objects, after the opaque floor and mannequins; ghosts below
    * the filled parts, then labels, then the edit affordances.
    */
  private val OrderGhost  = FootprintLayer.OrderGhost
  private val OrderFill   = FootprintLayer.OrderFill
  private val OrderLabel  = FootprintLayer.OrderLabel
  private val OrderHalo   = FootprintLayer.OrderHalo
  private val OrderHandle = FootprintLayer.OrderHandle

  private def flat(geo: BufferGeometry, mat: Material, y: Double, order: Int = OrderFill): Mesh =
    val m = Mesh(geo, mat)
    m.rotation.x = math.Pi / 2 // shape (x, y) -> local (x, 0, y): y along the foot, towards the toe (+z); drawn double-sided
    m.position.y = y
    m.asInstanceOf[js.Dynamic].renderOrder = order
    m.asInstanceOf[js.Dynamic].frustumCulled = false
    m

  // ---------- step numbers inside the footprints ----------
  private val textures = mutable.Map.empty[String, CanvasTexture]
  /** White bold numbers with a dark rim, on a transparent background: readable on every foot colour and the parquet. */
  private def texture(text: String): CanvasTexture =
    textures.getOrElseUpdate(text, {
      val canvas = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
      canvas.width = 256; canvas.height = 128
      val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
      val size = if text.length <= 1 then 104 else if text.length <= 3 then 88 else 66
      g.font = "800 " + size + "px system-ui, sans-serif"
      g.textAlign = "center"
      g.textBaseline = "middle"
      g.lineJoin = "round"
      g.lineWidth = 14
      g.strokeStyle = "rgba(10, 14, 24, 0.78)"
      g.strokeText(text, 128, 68)
      g.fillStyle = "#ffffff"
      g.fillText(text, 128, 68)
      val t = CanvasTexture(canvas)
      t.asInstanceOf[js.Dynamic].anisotropy = 4
      t
    })
  private lazy val numberGeometry: BufferGeometry = PlaneGeometry(1.0, 0.5)

  /** Where the numbers sit: the middle of the sole (unit along the shoe), between its back edge and the toe tip. */
  private def numberAlong(d: Dancer): Double =
    val keys = ShoeOutline.soleKeys(d)
    (keys.head.v + keys.last.v) / 2 - 0.02

  /** The step numbers of a footprint written inside its sole, scaled to the sole's width; the group turns so they read
    * upright from the camera (faceCamera), also from straight above.
    */
  private def numbers(fp: Footprint): Group =
    val g  = Group()
    val s  = FootprintShape.of(fp.dancer)
    val at = fp.center + Vec2(0, numberAlong(fp.dancer) * s.length).rotated(fp.yaw)
    g.position.set(at.x, Height + 3 * Lift, at.z)
    val w   = s.width * 0.95
    val mat = MeshBasicMaterial(js.Dynamic.literal(
      map = texture(fp.numbers + (if fp.edited then "*" else "")), transparent = true,
      opacity = if fp.stance then 1.0 else math.min(1.0, 0.5 + 1.2 * fp.strength),
      depthWrite = FootprintLayer.DepthWrite, depthTest = FootprintLayer.DepthTest,
      polygonOffset = true, polygonOffsetFactor = FootprintLayer.PolygonOffsetFactor, polygonOffsetUnits = FootprintLayer.PolygonOffsetUnits,
      toneMapped = false))
    val m = Mesh(numberGeometry, mat)
    m.scale.set(w, w, 1)
    m.rotation.x = -math.Pi / 2 // flat, text up = -z of the group; the group turns towards the camera (faceCamera)
    m.asInstanceOf[js.Dynamic].renderOrder = OrderLabel
    g.add(m)
    g

  // ---------- the next step: a glowing neon outline (a target) ----------
  private val ringGeometries = mutable.Map.empty[(ShoeOutline.Part, Dancer, Foot, Double, Double), BufferGeometry]
  /** A band around a shoeprint part between the outline offset by inner and by outer metres. */
  private def ring(part: ShoeOutline.Part, d: Dancer, f: Foot, inner: Double, outer: Double): BufferGeometry =
    ringGeometries.getOrElseUpdate((part, d, f, inner, outer), {
      val o  = ShoeOutline.outline(d, f, part, 32)
      val sh = polygon(ShoeOutline.offset(o, outer))
      sh.asInstanceOf[js.Dynamic].holes.push(polygon(ShoeOutline.offset(o, inner)))
      ShapeGeometry(sh, 1)
    })
  private val glowMaterials = mutable.Map.empty[(Int, Double, Boolean), Material]
  /** additive: the soft outer glow brightens the floor; the crisp ring is drawn normally so it keeps its neon colour. */
  private def glow(c: Int, opacity: Double, additive: Boolean = false): Material =
    glowMaterials.getOrElseUpdate((c, opacity, additive), MeshBasicMaterial(js.Dynamic.literal(
      color = c, transparent = true, opacity = opacity, depthWrite = false, depthTest = FootprintLayer.DepthTest, side = 2,
      toneMapped = false, blending = if additive then 2 else 1 /* Additive / Normal */,
      polygonOffset = true, polygonOffsetFactor = FootprintLayer.PolygonOffsetFactor, polygonOffsetUnits = FootprintLayer.PolygonOffsetUnits)))

  private def mark(fp: Footprint, active: Boolean, editMode: Boolean, handle: Boolean = false, glowOn: FootprintGlow = FootprintGlow.Default): Group =
    val g = Group()
    g.position.set(fp.center.x, Height, fp.center.z)
    g.rotation.y = fp.yaw
    // the stance footprint (weight on it) filled in a darker shade; every other one in the foot colour
    val c       = if fp.stance then FootprintColors.stance(fp.dancer, fp.foot) else color(fp.dancer, fp.foot)
    def level(a: Double) = math.max(0.02, math.round(a * 100) / 100.0) // cached materials per 1 % of opacity
    // danced (completed) steps are filled and dark: at least FootprintStyle.CompletedOpacity
    val opacity = level(if fp.status == FootprintStatus.Completed then math.max(fp.strength, FootprintStyle.CompletedOpacity) else fp.strength)
    val ghost   = level(fp.strength * 0.3)
    def part(name: ShoeOutline.Part, a: Double, y: Double = 0) =
      g.add(flat(geometry(name, fp.dancer, fp.foot), material(c, a), y, if a == ghost && ghost != opacity then OrderGhost else OrderFill))
    import ShoeOutline.Part
    // upcoming steps are outlines only (FootprintStyle); danced steps and the stance print are filled
    val outlineOnly = FootprintStyle.outlineOnly(fp)
    if outlineOnly then
      val a = level(FootprintStyle.outlineOpacity(fp))
      for q <- Seq(Part.Sole, Part.Heel) do
        g.add(flat(ring(q, fp.dancer, fp.foot, -FootprintStyle.OutlineWidth, 0.0), material(c, a), Lift, OrderFill))
    else fp.contact match
      case FootContact.Whole => // Step: the whole shoeprint, sole and heel
        Seq(Part.Sole, Part.Heel).foreach(part(_, opacity))
      case FootContact.Ball => // Tap: only the ball strip of the sole, the rest a ghost
        Seq(Part.Sole, Part.Heel).foreach(part(_, ghost))
        part(Part.Ball, opacity, Lift)
      case FootContact.Toe => // Tipp: only the front tip of the sole, the rest a ghost
        Seq(Part.Sole, Part.Heel).foreach(part(_, ghost))
        part(Part.Toe, opacity, Lift)
    val n = FootprintColors.neon(fp.dancer, fp.foot)
    if FootprintGlow.nextRing(fp, glowOn) then // "Next Step": a crisp neon ring around sole and heel, with a soft glow outside it
      for p <- Seq(Part.Sole, Part.Heel) do
        g.add(flat(ring(p, fp.dancer, fp.foot, 0.004, 0.02), glow(n, FootprintGlow.NextHaloOpacity), 2 * Lift, OrderLabel - 1))
        g.add(flat(ring(p, fp.dancer, fp.foot, 0.0045, 0.012), glow(n, 0.25, additive = true), 2 * Lift, OrderLabel - 1))
        g.add(flat(ring(p, fp.dancer, fp.foot, -0.001, 0.0045), glow(n, FootprintGlow.NextRingOpacity), 3 * Lift, OrderLabel - 1))
    for a <- FootprintGlow.stepEdge(fp, glowOn) do // "Steps": a subtle neon edge on the other numbered prints
      for p <- Seq(Part.Sole, Part.Heel) do
        g.add(flat(ring(p, fp.dancer, fp.foot, -0.0005, FootprintGlow.StepEdgeWidth - 0.0005), glow(n, a), 2 * Lift, OrderLabel - 1))
    if active then
      val s    = FootprintShape.of(fp.dancer)
      val halo = flat(haloGeometry, material(0xffffff, 0.9, overlay = true), 2 * Lift, OrderHalo)
      halo.scale.set(s.width * 0.72, s.length * 0.6, 1)
      g.add(halo)
    if handle then // the rotation handle beyond the toe, in the foot's own frame (+z = towards the toe)
      val s   = FootprintShape.of(fp.dancer)
      val tip = s.length / 2
      val stem = flat(handleStem, material(0xffffff, 0.85, overlay = true), 2 * Lift, OrderHandle)
      stem.position.z = tip + (Footprints.HandleGap - 0.012) / 2 + 0.004
      g.add(stem)
      val rim = flat(handleRim, material(0x1d2230, 0.9, overlay = true), 2 * Lift, OrderHandle)
      rim.position.z = tip + Footprints.HandleGap
      g.add(rim)
      val ball = flat(handleBall, material(if active then 0xf5c542 else 0xffffff, 0.95, overlay = true), 3 * Lift, OrderHandle + 1)
      ball.position.z = tip + Footprints.HandleGap
      g.add(ball)
    g

  /** Shows the footprints of both dancers, also of a hidden dancer (rebuilt only when they or the edit state change). */
  def show(prints: Vector[Footprint], editMode: Boolean, active: Option[Seq[FootprintKey]], handles: Set[FootprintKey] = Set.empty, glowOn: FootprintGlow = FootprintGlow.Default): Unit =
    basePrints = prints
    lastEditMode = editMode
    lastActive = active
    lastHandles = handles
    lastGlowOn = glowOn
    root.visible = true
    renderFootprints()

  private def renderFootprints(): Unit =
    val visible = if lastEditMode then basePrints else PivotArc.applyToFootprints(basePrints, shownPivotArcs)
    val key     = (visible, lastEditMode, lastActive, lastHandles, lastGlowOn)
    if key != shownKey then
      shownKey = key
      shown = visible
      root.asInstanceOf[js.Dynamic].clear()
      labelGroups.clear()
      visible.foreach { fp =>
        val isActive = lastActive.exists(_.exists(fp.keys.contains))
        root.add(mark(fp, isActive, lastEditMode, lastEditMode && fp.keys.exists(lastHandles.contains), lastGlowOn))
        val l = numbers(fp); labelGroups += l; root.add(l)
      }
      publish(visible, lastEditMode)

  def hide(): Unit =
    root.visible = false
    pivotRoot.visible = false
    basePrints = Vector.empty
    shownPivotArcs = Vector.empty
    shownStationaryKey = null
    if shownKey != null then
      shownKey = null
      shown = Vector.empty
      publish(Vector.empty, false)

  private def stationaryKey(arcs: Vector[PivotArc]): Vector[(Dancer, Foot, Vec2, Double, Double, Double)] =
    arcs.map(a => (a.dancer, a.foot, a.center, a.startYaw, a.pivotDeg, a.radius))

  /** Draws stationary circular-arc arrows around weighted supporting footprints with Pivot != 0, updates only their
    * in-arc progress bar/pointer when progress advances, and rotates the supporting footprint around its ball of foot.
    */
  def setPivotArcs(arcs: Vector[PivotArc]): Unit =
    pivotRoot.visible = root.visible && arcs.nonEmpty
    val sKey = stationaryKey(arcs)
    if sKey != shownStationaryKey then
      shownStationaryKey = sKey
      pivotRoot.asInstanceOf[js.Dynamic].clear()
      pivotLabelGroups.clear()
      pivotProgressGroups.clear()
      arcs.foreach { arc =>
        val (stationary, prog, lbl) = buildStationaryPivotArc(arc)
        pivotRoot.add(stationary)
        pivotRoot.add(prog)
        pivotProgressGroups += prog
        pivotLabelGroups += lbl
        pivotRoot.add(lbl)
      }
    if arcs != shownPivotArcs then
      shownPivotArcs = arcs
      arcs.zipWithIndex.foreach { (arc, idx) =>
        if idx < pivotProgressGroups.size then updatePivotProgress(pivotProgressGroups(idx), arc)
      }
      if root.visible then renderFootprints()

  /** Pivot arc / progress meshes and how many of them are depth-tested (headless checks). */
  /** depthTest of the material the Pivot arcs and their progress indicator are built with. */
  def pivotMaterialDepthTest: Boolean =
    material(0xffffff, 0.75, overlay = PivotArcLayer.Overlay).asInstanceOf[js.Dynamic].depthTest.asInstanceOf[Boolean]

  def pivotDepthInfo: (Int, Int) =
    var n = 0; var tested = 0
    pivotRoot.asInstanceOf[js.Dynamic].traverse((o: js.Dynamic) =>
      if !js.isUndefined(o.material) && o.material != null then
        n += 1
        if o.material.depthTest.asInstanceOf[Boolean] then tested += 1)
    (n, tested)

  def currentPivotArcs: Vector[PivotArc] = if pivotRoot.visible then shownPivotArcs else Vector.empty

  private def arcRibbon(startYaw: Double, sweep: Double, r: Double, halfW: Double): BufferGeometry =
    val steps = math.max(12, math.ceil(math.abs(sweep) / (math.Pi / 24)).toInt)
    val outer = (0 to steps).map { i =>
      val a = startYaw + sweep * (i.toDouble / steps)
      Vec2((r + halfW) * math.sin(a), (r + halfW) * math.cos(a))
    }.toVector
    val inner = (steps to 0 by -1).map { i =>
      val a = startYaw + sweep * (i.toDouble / steps)
      Vec2((r - halfW) * math.sin(a), (r - halfW) * math.cos(a))
    }.toVector
    ShapeGeometry(polygon(outer ++ inner), 1)

  private def radialTick(angle: Double, rInner: Double, rOuter: Double, halfThick: Double): BufferGeometry =
    val ux = math.sin(angle); val uz = math.cos(angle)
    val tx = math.cos(angle); val tz = -math.sin(angle)
    val pts = Vector(
      Vec2(rInner * ux - halfThick * tx, rInner * uz - halfThick * tz),
      Vec2(rOuter * ux - halfThick * tx, rOuter * uz - halfThick * tz),
      Vec2(rOuter * ux + halfThick * tx, rOuter * uz + halfThick * tz),
      Vec2(rInner * ux + halfThick * tx, rInner * uz + halfThick * tz)
    )
    ShapeGeometry(polygon(pts), 1)

  private def buildStationaryPivotArc(arc: PivotArc): (Group, Group, Group) =
    val g = Group()
    g.position.set(arc.center.x, Height + 2.5 * Lift, arc.center.z)
    val sweep     = arc.sweepRad
    val dir       = if sweep >= 0 then 1.0 else -1.0
    val r         = arc.radius
    val halfW     = 0.014
    val headLen   = 0.056
    val headHalfW = 0.030
    val headAngle = math.min(math.abs(sweep) * 0.45, headLen / r)
    val bodySweep = sweep - dir * headAngle

    // Stationary outer track bar + muted guide fill
    val trackGeo = arcRibbon(arc.startYaw, bodySweep, r, halfW + 0.003)
    val guideGeo = arcRibbon(arc.startYaw, bodySweep, r, halfW)
    val startTick = radialTick(arc.startYaw, r - halfW - 0.002, r + halfW + 0.002, 0.003)

    // Stationary arrowhead triangle at endYaw pointing along the rotation tangent
    val tipA    = arc.endYaw
    val baseA   = arc.startYaw + bodySweep
    val tipPt   = Vec2(r * math.sin(tipA), r * math.cos(tipA))
    val bOut    = Vec2((r + headHalfW) * math.sin(baseA), (r + headHalfW) * math.cos(baseA))
    val bIn     = Vec2((r - headHalfW) * math.sin(baseA), (r - headHalfW) * math.cos(baseA))
    val headGeo = ShapeGeometry(polygon(Vector(tipPt, bOut, bIn)), 1)

    val cFill    = FootprintColors.of(arc.dancer, arc.foot)
    val darkMat  = material(0x0f172a, 0.68, overlay = PivotArcLayer.Overlay)
    val guideMat = material(cFill, 0.34, overlay = PivotArcLayer.Overlay)
    val headMat  = material(cFill, 0.60, overlay = PivotArcLayer.Overlay)
    val tickMat  = material(0xffffff, 0.75, overlay = PivotArcLayer.Overlay)
    g.add(flat(trackGeo, darkMat, 0.0, OrderLabel - 1))
    g.add(flat(guideGeo, guideMat, Lift * 0.2, OrderLabel - 1))
    g.add(flat(startTick, tickMat, Lift * 0.3, OrderLabel))
    g.add(flat(headGeo, darkMat, Lift * 0.05, OrderLabel - 1))
    g.add(flat(headGeo, headMat, Lift * 0.25, OrderLabel - 1))

    // Dynamic progress container (shares stationary arc center; only its inner fill + pointer update)
    val prog = Group()
    prog.position.set(arc.center.x, Height + 2.5 * Lift, arc.center.z)
    updatePivotProgress(prog, arc)

    // Stationary degree label just outside the midpoint of the arc
    val midA = arc.startYaw + sweep * 0.5
    val lr   = r + 0.068
    val lg   = Group()
    lg.position.set(arc.center.x + lr * math.sin(midA), Height + 3.5 * Lift, arc.center.z + lr * math.cos(midA))
    val mat = MeshBasicMaterial(js.Dynamic.literal(
      map = texture(arc.label), transparent = true, opacity = 0.98,
      depthWrite = false, depthTest = FootprintLayer.DepthTest,
      polygonOffset = true, polygonOffsetFactor = FootprintLayer.PolygonOffsetFactor, polygonOffsetUnits = FootprintLayer.PolygonOffsetUnits,
      toneMapped = false))
    val m = Mesh(numberGeometry, mat)
    m.scale.set(0.14, 0.07, 1)
    m.rotation.x = -math.Pi / 2
    m.asInstanceOf[js.Dynamic].renderOrder = OrderLabel + 1
    lg.add(m)
    (g, prog, lg)

  /** Updates the in-arc progress fill and bright radial progress pointer inside the stationary Pivot arc bar. */
  private def updatePivotProgress(prog: Group, arc: PivotArc): Unit =
    prog.asInstanceOf[js.Dynamic].clear()
    val p         = arc.clampedProgress
    val sweep     = arc.sweepRad
    val dir       = if sweep >= 0 then 1.0 else -1.0
    val r         = arc.radius
    val halfW     = 0.014
    val headLen   = 0.056
    val headHalfW = 0.030
    val headAngle = math.min(math.abs(sweep) * 0.45, headLen / r)
    val bodySweep = sweep - dir * headAngle
    val progSweep = sweep * p
    val cNeon     = FootprintColors.neon(arc.dancer, arc.foot)
    val fillMat   = material(cNeon, 0.98, overlay = PivotArcLayer.Overlay)
    val haloMat   = glow(cNeon, 0.42, additive = true)

    // Filled neon progress bar inside the stationary arc track
    val filledBody =
      if dir >= 0 then math.min(progSweep, bodySweep) else math.max(progSweep, bodySweep)
    if math.abs(filledBody) > 0.008 then
      val fillGeo = arcRibbon(arc.startYaw, filledBody, r, halfW * 0.78)
      prog.add(flat(fillGeo, haloMat, Lift * 0.40, OrderLabel))
      prog.add(flat(fillGeo, fillMat, Lift * 0.55, OrderLabel))

    // Highlight arrowhead once progress enters the arrowhead zone
    if math.abs(progSweep) >= math.abs(bodySweep) - 1e-4 && p > 0.01 then
      val tipA    = arc.endYaw
      val baseA   = arc.startYaw + bodySweep
      val tipPt   = Vec2(r * math.sin(tipA), r * math.cos(tipA))
      val bOut    = Vec2((r + headHalfW) * math.sin(baseA), (r + headHalfW) * math.cos(baseA))
      val bIn     = Vec2((r - headHalfW) * math.sin(baseA), (r - headHalfW) * math.cos(baseA))
      val headGeo = ShapeGeometry(polygon(Vector(tipPt, bOut, bIn)), 1)
      prog.add(flat(headGeo, fillMat, Lift * 0.60, OrderLabel))

    // Crisp radial progress pointer ("Fortschrittszeiger") inside/across the stationary arc bar at currentYaw
    val curA     = arc.currentYaw
    val rimGeo   = radialTick(curA, r - halfW * 1.25, r + halfW * 1.25, 0.0055)
    val ptrGeo   = radialTick(curA, r - halfW * 1.10, r + halfW * 1.10, 0.0032)
    val rimMat   = material(0x0f172a, 0.92, overlay = PivotArcLayer.Overlay)
    val ptrMat   = material(0xffffff, 0.98, overlay = PivotArcLayer.Overlay)
    prog.add(flat(rimGeo, rimMat, Lift * 0.70, OrderLabel + 1))
    prog.add(flat(ptrGeo, ptrMat, Lift * 0.80, OrderLabel + 1))

  /** The footprints on screen now (including any active ball-of-foot pivot rotation; for picking in the edit mode). */
  def current: Vector[Footprint] = if root.visible then shown else Vector.empty

  /** The un-rotated base footprints on screen (used as the stationary anchor for PivotArcs). */
  def baseCurrent: Vector[Footprint] = if root.visible then basePrints else Vector.empty

  /** Turns the labels so their text reads upright from the camera (they stay flat on the floor). */
  def faceCamera(camera: Vector3, target: Vector3): Unit =
    val yaw = math.atan2(camera.x - target.x, camera.z - target.z)
    labelGroups.foreach(_.rotation.y = yaw)
    pivotLabelGroups.foreach(_.rotation.y = yaw)

  /** For the browser console and automated checks: dom.window.salsaFootprints. */
  private def publish(prints: Vector[Footprint], editMode: Boolean): Unit =
    val items = prints.map { fp =>
      js.Dynamic.literal(
        dancer = fp.dancer.toString, foot = fp.foot.toString, label = fp.label, counts = js.Array(fp.counts*),
        contact = Footprints.contactLabel(fp.contact), status = fp.status.label, x = fp.center.x, z = fp.center.z,
        ballX = fp.ballCenter.x, ballZ = fp.ballCenter.z,
        yaw = fp.yaw, edited = fp.edited, strength = math.round(fp.strength * 1000) / 1000.0,
        stance = fp.stance, next = fp.next, previous = fp.previous, numbers = fp.numbers)
    }
    dom.window.asInstanceOf[js.Dynamic].salsaFootprints =
      js.Dynamic.literal(editMode = editMode, count = prints.size, items = js.Array(items*))

/** The edit mode's pointer handling on the canvas: drag a footprint to move it on the floor; turn it with its rotation
  * handle (like PowerPoint / Google Slides: the hovered and the selected footprint show a ball on a short stem beyond the
  * toe; dragging it turns the foot about its centre so the toe follows the pointer; the handle is picked before the
  * footprints and the camera). Also: turn it by dragging with Shift
  * held (checked on every move, so Shift may also be pressed after the drag started) or with the right mouse button, or
  * with the mouse wheel / trackpad over it (also a Shift+wheel, which macOS delivers as a horizontal scroll); double click
  * changes its contact (Step, Tap, Tipp). Only while the edit mode is on; elsewhere the camera controls work as usual.
  *
  * The listeners sit on the WINDOW in the capture phase, so they run before OrbitControls' own listeners on the canvas in
  * every browser (listeners on the same element as OrbitControls ran after it where the at-target phase keeps the order of
  * registration, and OrbitControls then panned on Shift+drag and zoomed on the wheel). Picking is on the floor plane, so a
  * footprint can be grabbed even where a mannequin is in front of it. The edits go to setEdits (in memory; Main saves them
  * with "Speichern").
  */
final class FootprintEditor(
    canvas: dom.HTMLCanvasElement,
    camera: PerspectiveCamera,
    controls: OrbitControls,
    view: FootprintView,
    editMode: () => Boolean,
    edits: () => FootprintEdits,
    setEdits: FootprintEdits => Unit,
    beforeEdit: () => Unit,
    onSelect: Option[Footprint] => Unit = _ => ()
):
  import FootprintThree.*

  private final case class Drag(keys: Seq[FootprintKey], dancerYaw: Double, center: Vec2, last: Vec2, pointer: Double, rotate: Boolean = false)

  private var drag: Option[Drag] = None
  /** The footprint under the pointer (shows its handle) and the one clicked last (keeps its handle). */
  private var hovered: Option[Seq[FootprintKey]] = None
  private var selected: Option[Seq[FootprintKey]] = None
  /** The keys of the footprint being dragged (drawn with a halo). */
  def active: Option[Seq[FootprintKey]] = drag.map(_.keys)
  /** The keys of the footprints that show a rotation handle: the dragged, the hovered and the selected one. */
  def handles: Set[FootprintKey] = (drag.map(_.keys).toSeq ++ hovered.toSeq ++ selected.toSeq).flatten.toSet
  /** The currently selected footprint on screen, if any. */
  def selectedFootprint: Option[Footprint] = selected.flatMap(ks => view.current.find(_.keys.exists(ks.contains)))
  /** Programmatically selects a footprint (by keys) or clears selection. */
  def selectKeys(keys: Option[Seq[FootprintKey]]): Unit =
    selected = keys
    onSelect(selectedFootprint)

  private def withHandles: Vector[Footprint] = view.current.filter(_.keys.exists(handles.contains))

  /** The footprint whose rotation handle is under the pointer (picked first). */
  private def handleAt(e: dom.MouseEvent): Option[(Footprint, Vec2)] =
    floorPoint(e.clientX, e.clientY).flatMap(p => Footprints.pickHandle(withHandles, p).map(_ -> p))

  private val raycaster = Raycaster()
  private val floor     = Plane(Vector3(0, 1, 0), 0)

  /** The floor point (y = 0) under a pointer position, if the ray hits the floor. */
  def floorPoint(clientX: Double, clientY: Double): Option[Vec2] =
    val r   = canvas.getBoundingClientRect()
    val ndc = Vector2((clientX - r.left) / r.width * 2 - 1, -(clientY - r.top) / r.height * 2 + 1)
    raycaster.setFromCamera(ndc, camera)
    val hit = raycaster.ray.intersectPlane(floor, Vector3(0, 0, 0))
    Option(hit).filter(h => !js.isUndefined(h)).map(h => Vec2(h.x, h.z))

  private def hitAt(e: dom.MouseEvent): Option[(Footprint, Vec2)] =
    floorPoint(e.clientX, e.clientY).flatMap(p => Footprints.pick(view.current, p).map(_ -> p))

  private def onCanvas(e: dom.Event): Boolean = e.target.isInstanceOf[dom.HTMLCanvasElement] && (e.target eq canvas)

  private def swallow(e: dom.Event): Unit =
    e.preventDefault()
    e.stopImmediatePropagation()

  private val capture = js.Dynamic.literal(capture = true, passive = false).asInstanceOf[dom.EventListenerOptions]
  private def listen[E <: dom.Event](tpe: String)(f: E => Unit): Unit =
    dom.window.addEventListener(tpe, (e: E) => f(e), capture)

  listen[dom.PointerEvent]("pointerdown") { e =>
    if editMode() && onCanvas(e) then
      val onHandle = handleAt(e)
      onHandle.map((_, true)).orElse(hitAt(e).map((_, false))) match
        case Some(((fp, p), rotate)) =>
          beforeEdit()
          drag = Some(Drag(fp.keys, fp.dancerYaw, fp.center, p, e.pointerId, rotate))
          selected = Some(fp.keys)
          onSelect(Some(fp))
          controls.asInstanceOf[js.Dynamic].enabled = false
          try canvas.setPointerCapture(e.pointerId) catch case _: Throwable => ()
          canvas.style.cursor = if rotate then "crosshair" else "grabbing"
          swallow(e)
        case None =>
          selected = None // a click on the free floor deselects; the camera works as usual
          onSelect(None)
  }

  listen[dom.PointerEvent]("pointermove") { e =>
    drag match
      case Some(d) if d.pointer == e.pointerId =>
        floorPoint(e.clientX, e.clientY).foreach { p =>
          if d.rotate || Footprints.dragRotates(e.shiftKey, e.buttons) then
            setEdits(edits().rotateBy(d.keys, Footprints.handleTurn(d.center, d.last, p)))
            drag = Some(d.copy(last = p))
          else
            setEdits(edits().moveBy(d.keys, p - d.last, d.dancerYaw))
            drag = Some(d.copy(center = d.center + (p - d.last), last = p))
        }
        swallow(e)
      case Some(_) => ()
      case None =>
        if editMode() && onCanvas(e) then
          val h = handleAt(e)
          val f = if h.isDefined then None else hitAt(e)
          // keep the hovered footprint while the pointer is on its handle (the handle lies outside the foot)
          hovered = h.orElse(f).map(_._1.keys)
          canvas.style.cursor = if h.isDefined then "crosshair" else if f.isDefined then "grab" else ""
        else if canvas.style.cursor.nonEmpty && onCanvas(e) then canvas.style.cursor = ""
  }

  private def release(e: dom.PointerEvent): Unit =
    if drag.exists(_.pointer == e.pointerId) then
      drag = None
      controls.asInstanceOf[js.Dynamic].enabled = true
      canvas.style.cursor = if editMode() then "grab" else ""
      swallow(e)

  listen[dom.PointerEvent]("pointerup")(release)
  listen[dom.PointerEvent]("pointercancel")(release)

  listen[dom.MouseEvent]("dblclick") { e =>
    if editMode() && onCanvas(e) then hitAt(e).foreach { (fp, _) =>
      beforeEdit()
      setEdits(edits().withContact(fp.keys, Footprints.nextContact(fp.contact)))
      swallow(e)
    }
  }

  listen[dom.WheelEvent]("wheel") { e =>
    if editMode() && onCanvas(e) then hitAt(e).foreach { (fp, _) =>
      beforeEdit()
      val turn = Footprints.wheelTurn(e.deltaX, e.deltaY, e.deltaMode.toInt)
      if turn != 0.0 then setEdits(edits().rotateBy(fp.keys, turn))
      swallow(e) // never zoom the camera while the wheel is over a footprint in the edit mode
    }
  }

  listen[dom.MouseEvent]("contextmenu") { e =>
    if editMode() && onCanvas(e) && (drag.isDefined || hitAt(e).isDefined) then swallow(e)
  }

/** Keeps the footprint edits in the browser's localStorage, one versioned entry per figure (FootprintEditCodec format). */
final class LocalStorageFootprintEditStore extends KeyValueFootprintEditStore:
  private def storage: Option[dom.Storage] =
    try Option(dom.window.localStorage) catch case _: Throwable => None
  protected def get(key: String): Option[String] = storage.flatMap(s => Option(s.getItem(key)))
  protected def set(key: String, value: String): Unit = storage.foreach(_.setItem(key, value))
  protected def remove(key: String): Unit = storage.foreach(_.removeItem(key))
