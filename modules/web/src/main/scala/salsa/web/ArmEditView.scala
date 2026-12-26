package salsa.web

import org.scalajs.dom
import salsa.dsl.{Dancer, Hand}
import salsa.engine.*
import salsa.web.three.*
import scala.scalajs.js
import scala.scalajs.js.annotation.*

private object ArmThree:
  @js.native
  @JSImport("three", "Vector2")
  class Vector2(var x: Double, var y: Double) extends js.Object

  @js.native
  @JSImport("three", "Plane")
  class Plane() extends js.Object:
    def setFromNormalAndCoplanarPoint(normal: Vector3, point: Vector3): Plane = js.native

  @js.native
  @JSImport("three", "Ray")
  class Ray() extends js.Object:
    val origin: Vector3 = js.native
    val direction: Vector3 = js.native
    def intersectPlane(plane: Plane, target: Vector3): Vector3 = js.native

  @js.native
  @JSImport("three", "Raycaster")
  class Raycaster() extends js.Object:
    val ray: Ray = js.native
    def setFromCamera(coords: Vector2, camera: PerspectiveCamera): Unit = js.native

/** The eight arm control spheres (Leader/Follower x Left/Right x Elbow/Hand) and their pointer handling.
  *
  * Every frame, after the animation / procedural pose updated the rigs, `applyAndShow` reads the animated arm chains of
  * the visible bodies (mannequins or SMPL-X: bones LeftArm = shoulder, LeftForeArm = elbow, LeftHand = wrist), solves the
  * stored corrections with ArmIk and turns the shoulder and elbow bones accordingly. The spheres sit on the resulting
  * joints and are only drawn while the Edit-mode "Edit Arms" switch is on.
  *
  * Dragging: pointerdown on a sphere (window capture phase, before OrbitControls and the footprint editor), OrbitControls
  * off while dragging, pointer movement projected onto the camera-facing plane through the joint.
  */
final class ArmEditView(
    scene: Scene,
    canvas: dom.HTMLCanvasElement,
    camera: PerspectiveCamera,
    controls: OrbitControls,
    leaderMannequin: Object3D,
    followerMannequin: Object3D,
    active: () => Boolean,
    figure: () => String,
    beat: () => Double,
    edits: () => ArmEdits,
    setEdits: ArmEdits => Unit,
    beforeEdit: () => Unit
):
  import ArmThree.*

  private val root = Group()
  root.name = "ArmEditSpheres"
  scene.add(root)

  private final case class Rig(dancer: Dancer, node: Object3D, mannequin: Boolean)
  private final case class ArmBones(upper: js.Dynamic, fore: js.Dynamic, hand: js.Dynamic)
  private final case class ShownArm(chain: ArmChain, bones: ArmBones, source: ArmChain, frame: DancerFrame)
  private final case class RigInfo(rig: Rig, frame: DancerFrame)

  /** Base (animated) local rotations of the arm bones. A paused AnimationMixer does not rewrite bones whose clip time
    * did not change, so without restoring the base every frame the correction would be applied again on top of the
    * already corrected pose (the drag would run away).
    */
  private final case class BoneBase(bx: Double, by: Double, bz: Double, bw: Double, ax: Double, ay: Double, az: Double, aw: Double)
  private val boneBases = scala.collection.mutable.Map.empty[js.Dynamic, BoneBase]
  private val rigs = scala.collection.mutable.Map.empty[Dancer, RigInfo]

  private def quatOf(b: js.Dynamic): (Double, Double, Double, Double) =
    val q = b.quaternion
    (q.x.asInstanceOf[Double], q.y.asInstanceOf[Double], q.z.asInstanceOf[Double], q.w.asInstanceOf[Double])

  private def sameQ(a: (Double, Double, Double, Double), b: (Double, Double, Double, Double)): Boolean =
    math.abs(a._1 - b._1) < 1e-9 && math.abs(a._2 - b._2) < 1e-9 && math.abs(a._3 - b._3) < 1e-9 && math.abs(a._4 - b._4) < 1e-9

  /** Restores the animated rotation if this bone still carries the rotation we wrote last frame. */
  private def restoreBase(b: js.Dynamic): Unit =
    boneBases.get(b).foreach { s =>
      if sameQ(quatOf(b), (s.ax, s.ay, s.az, s.aw)) then b.quaternion.set(s.bx, s.by, s.bz, s.bw)
    }

  private def rememberBase(b: js.Dynamic): Unit =
    val (x, y, z, w) = quatOf(b)
    boneBases(b) = BoneBase(x, y, z, w, x, y, z, w)

  private def rememberApplied(b: js.Dynamic): Unit =
    boneBases.get(b).foreach { s =>
      val (x, y, z, w) = quatOf(b)
      boneBases(b) = s.copy(ax = x, ay = y, az = z, aw = w)
    }

  /** Upper-body frame: Spine2 (SMPL-X) or Spine (mannequin), else the rig node itself. */
  private def frameOf(r: Rig): DancerFrame =
    val bone = findBone(r.node, "Spine2").orElse(findBone(r.node, "Spine")).orElse(findBone(r.node, "Hips")).getOrElse(dyn(r.node))
    bone.updateMatrixWorld(true)
    val wq = Quaternion()
    bone.getWorldQuaternion(wq)
    val d = dyn(wq)
    DancerFrame(world(bone), Quat(d.x.asInstanceOf[Double], d.y.asInstanceOf[Double], d.z.asInstanceOf[Double], d.w.asInstanceOf[Double]))

  private val spheres = scala.collection.mutable.Map.empty[ArmHandle, Mesh]
  private val materials = scala.collection.mutable.Map.empty[ArmHandle, js.Dynamic]
  private val shown = scala.collection.mutable.Map.empty[(Dancer, Hand), ShownArm]
  private var hovered: Option[ArmHandle] = None
  private var dragged: Option[ArmHandle] = None

  private def colorOf(h: ArmHandle, highlight: Boolean): Int =
    if highlight then 0xfff176
    else (h.dancer, h.joint) match
      case (Dancer.Leader, ArmJoint.Elbow)   => 0x7dd3fc
      case (Dancer.Leader, ArmJoint.Hand)    => 0x1d4ed8
      case (Dancer.Follower, ArmJoint.Elbow) => 0xfda4af
      case _                                 => 0xbe123c

  ArmHandle.All.foreach { h =>
    val radius = if h.joint == ArmJoint.Hand then 0.045 else 0.036
    val mat = MeshBasicMaterial(js.Dynamic.literal(color = colorOf(h, false), transparent = true, opacity = 0.85, depthTest = false))
    val m = Mesh(SphereGeometry(radius, 18, 14), mat)
    m.asInstanceOf[js.Dynamic].renderOrder = 999
    m.name = "arm-sphere-" + h.id
    m.visible = false
    root.add(m)
    spheres(h) = m
    materials(h) = mat.asInstanceOf[js.Dynamic]
  }

  // ---- rig lookup -------------------------------------------------------------------------------------------

  private def dyn(o: Any): js.Dynamic = o.asInstanceOf[js.Dynamic]

  private def chainVisible(o: js.Dynamic): Boolean =
    var cur = o
    var ok  = true
    while ok && cur != null && !js.isUndefined(cur) do
      if !cur.visible.asInstanceOf[Boolean] then ok = false
      cur = cur.parent
    ok

  private def baseName(n: String): String = n.replaceAll("_\\d+$", "")

  private def findBone(node: Object3D, name: String): Option[js.Dynamic] =
    var found: Option[js.Dynamic] = None
    dyn(node).traverse((o: js.Dynamic) =>
      if found.isEmpty && baseName(o.name.asInstanceOf[String]) == name then found = Some(o))
    found

  private def rigOf(d: Dancer): Option[Rig] =
    val man = if d == Dancer.Leader then leaderMannequin else followerMannequin
    if chainVisible(dyn(man)) then Some(Rig(d, man, mannequin = true))
    else
      var found: Option[Rig] = None
      dyn(scene).traverse((o: js.Dynamic) =>
        if found.isEmpty && o.name.asInstanceOf[String] == d.toString && chainVisible(o) then
          val node = o.asInstanceOf[Object3D]
          if findBone(node, "LeftForeArm").isDefined then found = Some(Rig(d, node, mannequin = false)))
      found

  private def world(b: js.Dynamic): Vec3 =
    val v = Vector3()
    b.getWorldPosition(v)
    Vec3(v.x, v.y, v.z)

  private def localToWorld(b: js.Dynamic, x: Double, y: Double, z: Double): Vec3 =
    val v = Vector3(x, y, z)
    b.localToWorld(v)
    Vec3(v.x, v.y, v.z)

  private def bonesOf(r: Rig, side: Hand): Option[ArmBones] =
    val s = if side == Hand.Left then "Left" else "Right"
    for
      u <- findBone(r.node, s + "Arm")
      f <- findBone(r.node, s + "ForeArm")
      // the mannequin has no Hand joint (its hand is a mesh on the forearm); the hand point is computed from the forearm
      h <- if r.mannequin then Some(f) else findBone(r.node, s + "Hand")
    yield ArmBones(u, f, h)

  private def chainOf(r: Rig, b: ArmBones): ArmChain =
    val handPoint =
      if r.mannequin then localToWorld(b.fore, 0, -(ArmProportions.Forearm + ArmProportions.HandLength / 2), 0)
      else world(b.hand)
    ArmChain(world(b.upper), world(b.fore), handPoint)

  // ---- applying rotations -----------------------------------------------------------------------------------

  private def q(d: js.Dynamic): Quaternion = d.asInstanceOf[Quaternion]

  /** Turns bone `b` (world) so that the world direction `from` turns into `to`, keeping its twist. */
  private def rotateBoneTowards(b: js.Dynamic, from: Vec3, to: Vec3): Unit =
    if from.length > 1e-9 && to.length > 1e-9 then
      val (x, y, z, w) = ArmIk.rotationBetween(from, to)
      val delta = Quaternion()
      dyn(delta).set(x, y, z, w)
      val wq = Quaternion()
      b.getWorldQuaternion(wq)
      val nq = Quaternion()
      q(dyn(nq)).copy(delta)
      nq.multiply(wq)
      val parent = b.parent
      if parent != null && !js.isUndefined(parent) then
        val pq = Quaternion()
        parent.getWorldQuaternion(pq)
        pq.invert()
        pq.multiply(nq)
        q(b.quaternion).copy(pq)
      else q(b.quaternion).copy(nq)
      b.updateMatrixWorld(true)

  private def applyArm(r: Rig, side: Hand, target: ArmTarget, frame: DancerFrame): Option[ShownArm] =
    bonesOf(r, side).map { b =>
      restoreBase(b.upper)
      restoreBase(b.fore)
      rememberBase(b.upper)
      rememberBase(b.fore)
      b.upper.updateMatrixWorld(true)
      val source = chainOf(r, b)
      val shown =
        if target.isEmpty then ShownArm(source, b, source, frame)
        else
          // stored offsets are in the dancer's upper-body frame: turn them back into world directions
          val worldTarget = ArmTarget(target.elbow.map(frame.dirToWorld), target.hand.map(frame.dirToWorld))
          val sol = ArmIk.solve(source, worldTarget)
          rotateBoneTowards(b.upper, source.elbow - source.shoulder, sol.elbow - source.shoulder)
          val mid = chainOf(r, b)
          rotateBoneTowards(b.fore, mid.hand - mid.elbow, sol.hand - mid.elbow)
          ShownArm(chainOf(r, b), b, source, frame)
      rememberApplied(b.upper)
      rememberApplied(b.fore)
      shown
    }

  /** Applies the stored corrections to the visible rigs and places the spheres. Call once per frame after posing. */
  def applyAndShow(showSpheres: Boolean): Unit =
    shown.clear()
    rigs.clear()
    val fig = figure()
    val t   = beat()
    val e   = edits()
    for d <- Seq(Dancer.Leader, Dancer.Follower); r <- rigOf(d) do
      val frame = frameOf(r)
      rigs(d) = RigInfo(r, frame)
      for side <- Seq(Hand.Left, Hand.Right) do
        applyArm(r, side, e.at(fig, d, side, t), frame).foreach(s => shown((d, side)) = s)
    ArmHandle.All.foreach { h =>
      val m = spheres(h)
      shown.get((h.dancer, h.side)) match
        case Some(s) if showSpheres =>
          val p = if h.joint == ArmJoint.Elbow then s.chain.elbow else s.chain.hand
          m.position.set(p.x, p.y, p.z)
          m.visible = true
          val hi = hovered.contains(h) || dragged.contains(h)
          materials(h).color.setHex(colorOf(h, hi))
          val sc = if dragged.contains(h) then 1.35 else if hovered.contains(h) then 1.2 else 1.0
          m.scale.set(sc, sc, sc)
        case _ => m.visible = false
    }

  def hide(): Unit = spheres.values.foreach(_.visible = false)

  // ---- pointer handling -------------------------------------------------------------------------------------

  private val raycaster = Raycaster()

  private def setRay(clientX: Double, clientY: Double): Unit =
    val r = canvas.getBoundingClientRect()
    raycaster.setFromCamera(Vector2((clientX - r.left) / r.width * 2 - 1, -(clientY - r.top) / r.height * 2 + 1), camera)

  private def onCanvas(e: dom.Event): Boolean = e.target.isInstanceOf[dom.HTMLCanvasElement] && (e.target eq canvas)

  /** The visible sphere under the pointer (ray-sphere test, nearest first). */
  private def hitAt(e: dom.MouseEvent): Option[ArmHandle] =
    if !active() then None
    else
      setRay(e.clientX, e.clientY)
      val o = raycaster.ray.origin
      val d = raycaster.ray.direction
      val hits = ArmHandle.All.flatMap { h =>
        val m = spheres(h)
        if !m.visible then None
        else
          val radius = (if h.joint == ArmJoint.Hand then 0.045 else 0.036) * m.scale.x * 1.25
          val cx = m.position.x - o.x; val cy = m.position.y - o.y; val cz = m.position.z - o.z
          val tca = cx * d.x + cy * d.y + cz * d.z
          val d2  = cx * cx + cy * cy + cz * cz - tca * tca
          if tca > 0 && d2 <= radius * radius then Some((tca, h)) else None
      }
      // Overlapping spheres (e.g. the follower's two hands in a hold, ~10 px apart on She Goes): the sphere whose
      // centre is closest to the pointer wins, not the one nearest to the camera. Otherwise clicking the centre of the
      // sphere behind grabbed the sphere in front and edited the wrong arm.
      hits.minByOption { (tca, h) =>
        val m = spheres(h)
        val (sx, sy) = screenOf(m)
        val dx = sx - e.clientX
        val dy = sy - e.clientY
        (dx * dx + dy * dy, tca)
      }.map(_._2)

  private def swallow(e: dom.Event): Unit =
    e.preventDefault()
    e.stopImmediatePropagation()

  private val capture = js.Dynamic.literal(capture = true, passive = false).asInstanceOf[dom.EventListenerOptions]
  private def listen[E <: dom.Event](tpe: String)(f: E => Unit): Unit =
    dom.window.addEventListener(tpe, (e: E) => f(e), capture)

  private final case class Drag(
      handle: ArmHandle,
      pointer: Double,
      plane: Plane,
      startPoint: Vec3,
      startSphere: Vec3,
      source: ArmChain,
      frame: DancerFrame,
      startTarget: ArmTarget,
      beat: Double,
      figure: String
  )
  private var drag: Option[Drag] = None

  private def planePoint(clientX: Double, clientY: Double, plane: Plane): Option[Vec3] =
    setRay(clientX, clientY)
    val hit = raycaster.ray.intersectPlane(plane, Vector3())
    Option(hit).filter(h => !js.isUndefined(h)).map(h => Vec3(h.x, h.y, h.z))

  listen[dom.PointerEvent]("pointerdown") { e =>
    if active() && onCanvas(e) && e.button == 0 then
      hitAt(e).foreach { h =>
        shown.get((h.dancer, h.side)).foreach { s =>
          beforeEdit()
          val sphere = if h.joint == ArmJoint.Elbow then s.chain.elbow else s.chain.hand
          val n = Vector3()
          dyn(camera).getWorldDirection(n)
          val plane = Plane()
          plane.setFromNormalAndCoplanarPoint(n, Vector3(sphere.x, sphere.y, sphere.z))
          val start = planePoint(e.clientX, e.clientY, plane).getOrElse(sphere)
          val fig = figure()
          val t   = beat()
          val arm = ArmKey(h.dancer, h.side)
          // edit an existing keyframe near this beat, otherwise create one at this beat from the interpolated correction
          val kb = edits().keyframeNear(fig, arm, t).getOrElse(t)
          drag = Some(Drag(h, e.pointerId, plane, start, sphere, s.source, s.frame, edits().at(fig, arm, t), kb, fig))
          dragged = Some(h)
          controls.asInstanceOf[js.Dynamic].enabled = false
          try canvas.setPointerCapture(e.pointerId) catch case _: Throwable => ()
          canvas.style.cursor = "grabbing"
          swallow(e)
        }
      }
  }

  listen[dom.PointerEvent]("pointermove") { e =>
    drag match
      case Some(dr) if dr.pointer == e.pointerId =>
        planePoint(e.clientX, e.clientY, dr.plane).foreach { p =>
          val moved = dr.startSphere + (p - dr.startPoint)
          val h = dr.handle
          val next =
            if h.joint == ArmJoint.Hand then dr.startTarget.copy(hand = Some(dr.frame.dirToLocal(moved - dr.source.hand)))
            else
              val handTarget = dr.startTarget.hand.map(o => dr.source.hand + dr.frame.dirToWorld(o)).getOrElse(dr.source.hand)
              val elbow = ArmIk.elbowOnCircle(dr.source, handTarget, moved)
              dr.startTarget.copy(elbow = Some(dr.frame.dirToLocal(elbow - dr.source.elbow)))
          setEdits(edits().set(dr.figure, ArmKey(h.dancer, h.side), dr.beat, next))
        }
        swallow(e)
      case Some(_) => ()
      case None =>
        if active() && onCanvas(e) then
          hovered = hitAt(e)
          if hovered.isDefined then canvas.style.cursor = "grab"
        else if dragged.isEmpty then hovered = None
  }

  private def release(e: dom.PointerEvent): Unit =
    if drag.exists(_.pointer == e.pointerId) then
      drag = None
      dragged = None
      controls.asInstanceOf[js.Dynamic].enabled = true
      canvas.style.cursor = ""
      swallow(e)

  listen[dom.PointerEvent]("pointerup")(release)
  listen[dom.PointerEvent]("pointercancel")(release)

  /** Screen position (CSS px) of a sphere's centre. */
  private def screenOf(m: Mesh): (Double, Double) =
    val v = Vector3(m.position.x, m.position.y, m.position.z).asInstanceOf[js.Dynamic].project(camera)
    val r = canvas.getBoundingClientRect()
    (r.left + (v.x.asInstanceOf[Double] + 1) / 2 * r.width, r.top + (1 - v.y.asInstanceOf[Double]) / 2 * r.height)

  /** Screen positions (CSS px) of the visible spheres, for automated checks. */
  def screenStatus(): js.Array[js.Dynamic] =
    js.Array(ArmHandle.All.flatMap { h =>
      val m = spheres(h)
      if !m.visible then None
      else
        val v = Vector3(m.position.x, m.position.y, m.position.z).asInstanceOf[js.Dynamic].project(camera)
        val r = canvas.getBoundingClientRect()
        Some(js.Dynamic.literal(id = h.id, x = r.left + (v.x.asInstanceOf[Double] + 1) / 2 * r.width,
          y = r.top + (1 - v.y.asInstanceOf[Double]) / 2 * r.height,
          wx = m.position.x, wy = m.position.y, wz = m.position.z))
    }*)

  def shownArms(): Int = shown.size

  /** Current arm geometry of a visible dancer (shown = edited pose, source = animated pose), for Learn / Apply Hold. */
  def snapshot(d: Dancer): Option[DancerArmSnapshot] =
    for
      info <- rigs.get(d)
      l <- shown.get((d, Hand.Left))
      rr <- shown.get((d, Hand.Right))
    yield
      val r = info.rig
      val anchors = scala.collection.mutable.Map.empty[String, Vec3]
      anchors("left-hand") = l.chain.hand
      anchors("right-hand") = rr.chain.hand
      anchors("left-elbow") = l.chain.elbow
      anchors("right-elbow") = rr.chain.elbow
      anchors("left-shoulder") = l.chain.shoulder
      anchors("right-shoulder") = rr.chain.shoulder
      anchors("chest") = info.frame.origin
      for (name, key) <- Seq("Spine2" -> "upper-back", "Spine1" -> "back", "Spine" -> "spine", "Neck" -> "neck") do
        findBone(r.node, name).foreach(b => anchors(key) = world(b))
      DancerArmSnapshot(info.frame, l.source.shoulder, rr.source.shoulder, l.chain, rr.chain, anchors.toMap)

  /** The animated (uncorrected) arm chain of a visible dancer. */
  def sourceChain(d: Dancer, s: Hand): Option[ArmChain] = shown.get((d, s)).map(_.source)
