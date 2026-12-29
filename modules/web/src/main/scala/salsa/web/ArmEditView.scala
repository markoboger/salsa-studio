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

  @js.native
  @JSImport("three", "LineBasicMaterial")
  class LineBasicMaterial(params: js.Dynamic) extends js.Object

  @js.native
  @JSImport("three", "Line")
  class Line(geometry: BufferGeometry, material: LineBasicMaterial) extends Object3D

  @js.native
  @JSImport("three", "Float32BufferAttribute")
  class Float32BufferAttribute(array: js.Array[Double], itemSize: Int) extends js.Object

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
  /** `wrist` is the wrist joint bone (LeftHand / RightHand) whose rotation orients the palm; None on the mannequin. */
  private final case class ArmBones(upper: js.Dynamic, fore: js.Dynamic, hand: js.Dynamic, clavicle: Option[js.Dynamic] = None, wrist: Option[js.Dynamic] = None)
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

  private val magnetRoot = Group()
  magnetRoot.name = "HoldMagnetMarkers"
  scene.add(magnetRoot)

  private val magnetMarkers = scala.collection.mutable.Map.empty[AttractorSite, Mesh]
  private val magnetLines   = scala.collection.mutable.Map.empty[MagnetPair, (Object3D, BufferGeometry)]
  private var lastMagnetResult: MagnetSolveResult = MagnetSolveResult.Empty
  private var lastBaseSites: Map[AttractorSite, Vec3] = Map.empty
  private var lastAfterSites: Map[AttractorSite, Vec3] = Map.empty
  private var lastVisibleRigs: Map[Dancer, RigInfo] = Map.empty
  private val boneCache: js.Dynamic = js.Dynamic.newInstance(js.Dynamic.global.WeakMap)()
  private val lastRig = scala.collection.mutable.Map.empty[Dancer, Rig]
  private var lastHandDisplacement: Double = 0.0
  private var lastSpacingDelta: Double = 0.0
  private var lastElbowSeat: Option[HoldAttractors.ElbowSeat] = None
  private final case class SpacingMark(node: js.Dynamic, dx: Double, dz: Double, px: Double, py: Double, pz: Double)
  private val spacingMarks = scala.collection.mutable.Map.empty[Dancer, SpacingMark]

  private def magnetSettingsEnabled(weights: Map[MagnetPair, Double]): Boolean = weights.values.exists(_ > 1e-4)

  private def undoSpacing(): Unit =
    spacingMarks.foreach { (_, m) =>
      val x = m.node.position.x.asInstanceOf[Double]
      val y = m.node.position.y.asInstanceOf[Double]
      val z = m.node.position.z.asInstanceOf[Double]
      if math.abs(x - m.px) < 1e-6 && math.abs(y - m.py) < 1e-6 && math.abs(z - m.pz) < 1e-6 then
        m.node.position.set(x - m.dx, y, z - m.dz)
        m.node.updateMatrixWorld(true)
    }
    spacingMarks.clear()

  private def shiftNode(d: Dancer, node: Object3D, worldDx: Double, worldDz: Double): Unit =
    val n = dyn(node)
    val parent = n.parent
    val sx = if parent != null && !js.isUndefined(parent) then parent.scale.x.asInstanceOf[Double] else 1.0
    val lx = if sx < 0 then -worldDx else worldDx
    val x = n.position.x.asInstanceOf[Double]
    val y = n.position.y.asInstanceOf[Double]
    val z = n.position.z.asInstanceOf[Double]
    n.position.set(x + lx, y, z + worldDz)
    n.updateMatrixWorld(true)
    spacingMarks(d) = SpacingMark(n, lx, worldDz, x + lx, y, z + worldDz)

  private def hipsOf(r: Rig): Vec3 =
    findBone(r.node, "Hips").orElse(findBone(r.node, "Pelvis")).map(world).getOrElse(world(dyn(r.node)))

  AttractorSite.All.foreach { site =>
    val (color, radius) = site match
      case AttractorSite.LeaderRightShoulder | AttractorSite.FollowerLeftShoulderBlade => (0xfbbf24, 0.022)
      case AttractorSite.LeaderLeftPalm | AttractorSite.LeaderRightPalm                => (0x38bdf8, 0.018)
      case AttractorSite.FollowerLeftPalm | AttractorSite.FollowerRightPalm            => (0xfb7185, 0.018)
      case AttractorSite.LeaderRightUpperArmOuter                                      => (0xc084fc, 0.02)
      case AttractorSite.FollowerLeftUpperArmInner                                     => (0xfb923c, 0.02)
    val mat = MeshBasicMaterial(js.Dynamic.literal(color = color, transparent = true, opacity = 0.9, depthTest = false))
    val m   = Mesh(SphereGeometry(radius, 14, 10), mat)
    m.asInstanceOf[js.Dynamic].renderOrder = 998
    m.name = "magnet-site-" + site.id
    m.visible = false
    magnetRoot.add(m)
    magnetMarkers(site) = m
  }

  MagnetPair.All.foreach { pair =>
    val geom = BufferGeometry()
    geom.asInstanceOf[js.Dynamic].setAttribute("position", Float32BufferAttribute(js.Array(0.0, 0.0, 0.0, 0.0, 0.0, 0.0), 3))
    val color = if pair.isBodyContact then 0xfbbf24 else 0x2dd4bf
    val mat   = LineBasicMaterial(js.Dynamic.literal(color = color, transparent = true, opacity = 0.85, depthTest = false))
    val line  = Line(geom, mat)
    line.asInstanceOf[js.Dynamic].renderOrder = 997
    line.name = "magnet-line-" + pair.id
    line.visible = false
    magnetRoot.add(line)
    magnetLines(pair) = (line, geom)
  }

  private def upperArmSite(r: Rig, site: AttractorSite): Option[Vec3] =
    val side = if site == AttractorSite.LeaderRightUpperArmOuter then Hand.Right else Hand.Left
    bonesOf(r, side).map { b =>
      val chain = chainOf(r, b)
      if site == AttractorSite.LeaderRightUpperArmOuter then HoldAttractors.leaderElbowMagnet(chain)
      else HoldAttractors.followerElbowMagnet(chain)
    }

  private def siteWorld(r: Rig, site: AttractorSite): Option[Vec3] =
    if site.isUpperArm then upperArmSite(r, site)
    else
      val a = AttractorSite.anchorOf(site)
      findBone(r.node, a.boneName)
        .map(b => localToWorld(b, a.localOffset.x, a.localOffset.y, a.localOffset.z))
        .orElse(
          findBone(r.node, a.fallbackBoneName)
            .map(b => localToWorld(b, a.fallbackOffset.x, a.fallbackOffset.y, a.fallbackOffset.z))
        )

  private def collectSites(visibleRigs: Map[Dancer, RigInfo]): Map[AttractorSite, Vec3] =
    AttractorSite.All.flatMap { site =>
      visibleRigs.get(site.dancer).flatMap(info => siteWorld(info.rig, site).map(p => site -> p))
    }.toMap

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

  private def boneMapOf(node: Object3D): js.Dictionary[js.Dynamic] =
    val cached = boneCache.get(node)
    if !js.isUndefined(cached) && cached != null then cached.asInstanceOf[js.Dictionary[js.Dynamic]]
    else
      val map = js.Dictionary.empty[js.Dynamic]
      dyn(node).traverse((o: js.Dynamic) => {
        val bn = baseName(o.name.asInstanceOf[String])
        if !map.contains(bn) then map(bn) = o
      })
      boneCache.set(node, map)
      map

  private def findBone(node: Object3D, name: String): Option[js.Dynamic] =
    boneMapOf(node).get(name)

  private def attachedToScene(o: js.Dynamic): Boolean =
    var cur = o
    while cur != null && !js.isUndefined(cur) do
      if cur eq dyn(scene) then return true
      cur = cur.parent
    false

  private def rigOf(d: Dancer): Option[Rig] =
    val man = if d == Dancer.Leader then leaderMannequin else followerMannequin
    if chainVisible(dyn(man)) then
      val r = Rig(d, man, mannequin = true)
      lastRig(d) = r
      Some(r)
    else
      lastRig.get(d).filter(r => !r.mannequin && chainVisible(dyn(r.node)) && attachedToScene(dyn(r.node))).orElse {
        var found: Option[Rig] = None
        dyn(scene).traverse((o: js.Dynamic) =>
          if found.isEmpty && o.name.asInstanceOf[String] == d.toString && chainVisible(o) then
            val node = o.asInstanceOf[Object3D]
            if findBone(node, "LeftForeArm").isDefined then found = Some(Rig(d, node, mannequin = false)))
        found.foreach(r => lastRig(d) = r)
        found
      }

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
    yield
      // SMPL-X / FlowHMR / PromptHMR: LeftShoulder / RightShoulder is the clavicle parenting LeftArm / RightArm.
      // The mannequin (and any rig without a separate clavicle) has none: the follow-through is a no-op there.
      val clav =
        if r.mannequin then None
        else
          findBone(r.node, s + "Shoulder").filter { c =>
            val par = u.parent
            par != null && !js.isUndefined(par) && (par eq c)
          }
      // The wrist bone is the Hand joint; the mannequin has none (its hand is a mesh on the forearm): no-op there.
      val wrist = if r.mannequin then None else findBone(r.node, s + "Hand")
      ArmBones(u, f, h, clav, wrist)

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

  private def applyArmSolved(
      r: Rig,
      b: ArmBones,
      source: ArmChain,
      frame: DancerFrame,
      manualTarget: ArmTarget,
      magnetWorldHandOffset: Option[Vec3],
      magnetWorldElbowOffset: Option[Vec3] = None
  ): ShownArm =
    // stored manual offsets are in the dancer's upper-body frame: turn them back into world directions.
    // Manual edits take precedence over magnetic pull on the same hand so user edits are never overwritten.
    val manualWorldHand  = manualTarget.hand.map(frame.dirToWorld)
    val manualWorldElbow = manualTarget.elbow.map(frame.dirToWorld)
    val combinedTarget   = ArmTarget(manualWorldElbow.orElse(magnetWorldElbowOffset), manualWorldHand.orElse(magnetWorldHandOffset))
    val result =
      if combinedTarget.isEmpty then ShownArm(source, b, source, frame)
      else
        val sol = ArmIk.solve(source, combinedTarget)
        rotateBoneTowards(b.upper, source.elbow - source.shoulder, sol.elbow - source.shoulder)
        val mid = chainOf(r, b)
        rotateBoneTowards(b.fore, mid.hand - mid.elbow, sol.hand - mid.elbow)
        ShownArm(chainOf(r, b), b, source, frame)
    rememberApplied(b.upper)
    rememberApplied(b.fore)
    result

  /** Palm site and its magnetic target for one arm, from the active (non-elbow) magnet pairs. */
  private def palmTargetOf(
      d: Dancer,
      side: Hand,
      sites: Map[AttractorSite, Vec3],
      weights: Map[MagnetPair, Double]
  ): Option[(AttractorSite, Vec3, Double)] =
    val palmSite = AttractorSite.palmOf(d, side)
    val cands = MagnetPair.All.flatMap { pair =>
      val w = weights.getOrElse(pair, 0.0)
      if w <= 1e-4 || pair.isElbowPair then None
      else if pair.a == palmSite then sites.get(pair.b).map(t => (palmSite, t, w))
      else if pair.b == palmSite then sites.get(pair.a).map(t => (palmSite, t, w))
      else None
    }
    cands.maxByOption(_._3)

  /** Wrist / palm follow-through for one arm: gently rotate the wrist bone so the palm site swings toward its target.
    * Returns true if the wrist was rotated. No-op without a wrist bone (mannequin) or without a target.
    */
  private def applyWristFollow(
      d: Dancer,
      side: Hand,
      b: ArmBones,
      sites: Map[AttractorSite, Vec3],
      weights: Map[MagnetPair, Double],
      strength: Double,
      manualHand: Boolean
  ): Boolean =
    var moved = false
    b.wrist.foreach { h =>
      if !manualHand && strength > 1e-6 then
        for
          (palmSite, target, w) <- palmTargetOf(d, side, sites, weights)
          palm                  <- sites.get(palmSite)
        do
          val wrist  = world(h)
          val follow = HoldAttractors.wristPalmFollow(wrist, palm, target, math.min(1.0, w * strength), strength)
          if !follow.isZero then
            val from = palm - wrist
            val to   = HoldAttractors.rotateVector(from, follow.axis, follow.angleRad)
            rotateBoneTowards(h, from, to)
            moved = true
      rememberApplied(h)
    }
    moved

  /** Palm-position compensation: wrist position that puts this arm's palm site on its magnetic target, keeping the
    * current (post-swivel / post-follow) palm offset. None if the arm has no wrist bone or no palm target.
    */
  private def compensatedPalmWrist(
      r: Rig,
      d: Dancer,
      side: Hand,
      b: ArmBones,
      sites: Map[AttractorSite, Vec3],
      weights: Map[MagnetPair, Double]
  ): Option[Vec3] =
    if b.wrist.isEmpty then None
    else
      for
        (palmSite, target, _) <- palmTargetOf(d, side, sites, weights)
        palm                  <- sites.get(palmSite)
      yield HoldAttractors.compensatedWristTarget(chainOf(r, b).hand, palm, target)

  /** Reads uncorrected source-pose world positions of all surface attractors on the visible rigs.
    * Undoes any previous frame's spacing and restores animated base rotations so live hold detection never latches
    * onto post-magnet IK poses. Safe to call right before applyAndShow on the same frame.
    */
  def sampleSourceSites(): Map[AttractorSite, Vec3] =
    undoSpacing()
    val sampledRigs = scala.collection.mutable.Map.empty[Dancer, RigInfo]
    for d <- Seq(Dancer.Leader, Dancer.Follower); r <- rigOf(d) do
      val frame = frameOf(r)
      sampledRigs(d) = RigInfo(r, frame)
      for side <- Seq(Hand.Left, Hand.Right); b <- bonesOf(r, side) do
        restoreBase(b.upper)
        restoreBase(b.fore)
        rememberBase(b.upper)
        rememberBase(b.fore)
        b.clavicle.foreach { c =>
          restoreBase(c)
          rememberBase(c)
          c.updateMatrixWorld(true)
        }
        b.wrist.foreach { h =>
          restoreBase(h)
          rememberBase(h)
          h.updateMatrixWorld(true)
        }
        b.upper.updateMatrixWorld(true)
    collectSites(sampledRigs.toMap)

  /** Applies magnetic hold attractors and stored manual arm corrections to the visible rigs, and places markers.
    * Call once per frame after posing.
    */
  def applyAndShow(
      showSpheres: Boolean,
      magnetWeights: Map[MagnetPair, Double] = Map.empty,
      magnetStrength: Double = 1.0,
      showMagnetMarkers: Boolean = false,
      autoSpacing: Boolean = true
  ): Unit =
    undoSpacing()
    val cleanWeights = HoldAttractors.exclusiveHandWeights(magnetWeights)
    shown.clear()
    rigs.clear()
    val fig = figure()
    val t   = beat()
    val e   = edits()

    // Pass 1: find visible rigs, restore animated base arm rotations, and read base chains + surface sites.
    val baseArms = scala.collection.mutable.Map.empty[(Dancer, Hand), (Rig, ArmBones, ArmChain, DancerFrame)]
    for d <- Seq(Dancer.Leader, Dancer.Follower); r <- rigOf(d) do
      val frame = frameOf(r)
      rigs(d) = RigInfo(r, frame)
      for side <- Seq(Hand.Left, Hand.Right); b <- bonesOf(r, side) do
        restoreBase(b.upper)
        restoreBase(b.fore)
        rememberBase(b.upper)
        rememberBase(b.fore)
        // clavicle (shoulder girdle): restore the animated base too, so the follow-through never accumulates
        b.clavicle.foreach { c =>
          restoreBase(c)
          rememberBase(c)
          c.updateMatrixWorld(true)
        }
        // wrist (hand bone): restore the animated base too, so the palm follow-through never accumulates
        b.wrist.foreach { h =>
          restoreBase(h)
          rememberBase(h)
          h.updateMatrixWorld(true)
        }
        b.upper.updateMatrixWorld(true)
        baseArms((d, side)) = (r, b, chainOf(r, b), frame)

    var visibleRigs = rigs.toMap
    var baseSites   = collectSites(visibleRigs)
    lastBaseSites   = baseSites

    def solveNow(sites: Map[AttractorSite, Vec3], arms: Map[(Dancer, Hand), ArmChain]): MagnetSolveResult =
      if cleanWeights.nonEmpty && magnetStrength > 1e-6 then
        HoldAttractors.solve(sites, arms, cleanWeights, magnetStrength)
      else MagnetSolveResult.Empty

    var magnetRes = solveNow(baseSites, baseArms.view.mapValues(_._3).toMap)
    val displacement = HoldAttractors.maxHandDisplacement(magnetRes)
    // Reach-driven spacing: the handhold and arm comfort define the couple distance (no arbitrary cap, no pushing
    // apart when the arms can already reach comfortably). Independent of magnet strength.
    val spacing =
      if magnetSettingsEnabled(cleanWeights) && magnetStrength > 1e-6 then
        HoldAttractors.reachSpacing(baseSites, baseArms.view.mapValues(_._3).toMap, cleanWeights, autoSpacing)
      else 0.0
    lastHandDisplacement = displacement
    lastSpacingDelta = spacing
    if math.abs(spacing) > 1e-5 then
      for
        lr <- visibleRigs.get(Dancer.Leader)
        fr <- visibleRigs.get(Dancer.Follower)
      do
        val axis = HoldAttractors.separationAxis(hipsOf(lr.rig), hipsOf(fr.rig))
        shiftNode(Dancer.Leader, lr.rig.node, -axis.x * spacing * 0.5, -axis.z * spacing * 0.5)
        shiftNode(Dancer.Follower, fr.rig.node, axis.x * spacing * 0.5, axis.z * spacing * 0.5)
      for ((d, side), (r, b, _, frame)) <- baseArms.toVector do
        b.upper.updateMatrixWorld(true)
        baseArms((d, side)) = (r, b, chainOf(r, b), frame)
      visibleRigs = rigs.toMap
      baseSites = collectSites(visibleRigs)
      magnetRes = solveNow(baseSites, baseArms.view.mapValues(_._3).toMap)
    lastMagnetResult = magnetRes

    // Clavicle / shoulder-girdle follow-through: gently swing the clavicle so the shoulder joint moves toward the
    // magnetic wrist target, then rebuild the arm chain from the shifted shoulder.
    var clavicleMoved = false
    for ((d, side), (r, b, source, frame)) <- baseArms.toVector do
      b.clavicle match
        case Some(c) =>
          val manual = e.at(fig, d, side, t)
          val off = magnetRes.offsetFor(d, side)
          val follow =
            if manual.hand.isDefined || off.isEmpty then HoldAttractors.ClavicleFollow.None
            else
              val pull = magnetRes.pairStats.filter(st => st.pair.usesArm(d, side)).map(_.weight).maxOption.getOrElse(0.0)
              HoldAttractors.clavicleFollow(world(c), source, source.hand + off.get, pull, magnetStrength)
          if !follow.isZero then
            val from = source.shoulder - world(c)
            val to   = HoldAttractors.rotateVector(from, follow.axis, follow.angleRad)
            rotateBoneTowards(c, from, to)
            clavicleMoved = true
          rememberApplied(c)
        case None => ()
    if clavicleMoved then
      for ((d, side), (r, b, _, frame)) <- baseArms.toVector do
        b.upper.updateMatrixWorld(true)
        baseArms((d, side)) = (r, b, chainOf(r, b), frame)
      baseSites = collectSites(visibleRigs)
      magnetRes = solveNow(baseSites, baseArms.view.mapValues(_._3).toMap)
      lastMagnetResult = magnetRes

    for ((d, side), (r, b, source, frame)) <- baseArms do
      val solved = applyArmSolved(r, b, source, frame, e.at(fig, d, side, t), magnetRes.offsetFor(d, side))
      shown((d, side)) = solved

    // Wrist / palm follow-through: turn each wrist so its palm site swings toward its magnetic target and rests flush.
    if cleanWeights.nonEmpty && magnetStrength > 1e-6 then
      val ikSites = collectSites(visibleRigs)
      for ((d, side), (r, b, source, frame)) <- baseArms do
        applyWristFollow(d, side, b, ikSites, cleanWeights, magnetStrength, e.at(fig, d, side, t).hand.isDefined)

    lastElbowSeat = None
    val elbowW = cleanWeights.getOrElse(MagnetPair.ElbowUpperArm, 0.0) * magnetStrength
    if elbowW > 1e-4 then
      for
        l <- shown.get((Dancer.Leader, Hand.Right))
        f <- shown.get((Dancer.Follower, Hand.Left))
        fb <- baseArms.get((Dancer.Follower, Hand.Left))
        lb <- baseArms.get((Dancer.Leader, Hand.Right))
      do
        val mutual = HoldAttractors.seatMutualElbows(l.chain, f.chain, elbowW)
        val followerOnly = HoldAttractors.seatFollowerElbow(l.chain, f.chain, elbowW)
        val manualF = e.at(fig, Dancer.Follower, Hand.Left, t)
        val manualL = e.at(fig, Dancer.Leader, Hand.Right, t)
        val beforeSites = collectSites(visibleRigs)
        val beforeElbow = siteDistance(beforeSites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
        val beforeShoulder = siteDistance(beforeSites, AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
        val beforeScapula = siteDistance(beforeSites, AttractorSite.LeaderRightPalm, AttractorSite.FollowerLeftShoulderBlade)

        final case class Kept(
            b: ArmBones,
            upper: (Double, Double, Double, Double),
            fore: (Double, Double, Double, Double),
            wrist: Option[(Double, Double, Double, Double)]
        )
        def kept(b: ArmBones): Kept = Kept(b, quatOf(b.upper), quatOf(b.fore), b.wrist.map(quatOf))
        def revert(k: Kept): Unit =
          k.b.upper.quaternion.set(k.upper._1, k.upper._2, k.upper._3, k.upper._4)
          k.b.fore.quaternion.set(k.fore._1, k.fore._2, k.fore._3, k.fore._4)
          for h <- k.b.wrist; wq <- k.wrist do h.quaternion.set(wq._1, wq._2, wq._3, wq._4)
          k.b.upper.updateMatrixWorld(true)
          // keep the remembered "applied" rotations in sync, otherwise next frame's restoreBase would not
          // recognise the reverted pose as ours and the correction would stick (e.g. when returning to 0 %)
          rememberApplied(k.b.upper)
          rememberApplied(k.b.fore)
          k.b.wrist.foreach(rememberApplied)

        def palmGap(sites: Map[AttractorSite, Vec3], a: AttractorSite, b: AttractorSite): Double = siteDistance(sites, a, b)

        /** Re-solves the given arms from their (clavicle-adjusted) base chains with the seated elbow targets, then runs
          * the wrist / palm follow-through and, if a palm was dragged off its contact by the swivel, re-anchors the palm
          * by compensating the wrist IK target with the updated palm offset (palm - wrist).
          */
        def trySeat(seat: HoldAttractors.ElbowSeat, moveLeader: Boolean, moveFollower: Boolean): Option[(Map[AttractorSite, Vec3], ShownArm, ShownArm)] =
          val keptL = kept(lb._2)
          val keptF = kept(fb._2)
          var newL = l
          var newF = f
          def solveLeader(handWorld: Option[Vec3]): Unit =
            val (r, b, source, frame) = lb
            restoreBase(b.upper)
            restoreBase(b.fore)
            b.wrist.foreach(restoreBase)
            b.upper.updateMatrixWorld(true)
            val handOff = handWorld.map(_ - source.hand).orElse(magnetRes.offsetFor(Dancer.Leader, Hand.Right))
            newL = applyArmSolved(r, b, source, frame, manualL, handOff, Some(seat.leaderElbow - source.elbow))
          def solveFollower(handWorld: Option[Vec3]): Unit =
            val (r, b, source, frame) = fb
            restoreBase(b.upper)
            restoreBase(b.fore)
            b.wrist.foreach(restoreBase)
            b.upper.updateMatrixWorld(true)
            val handOff = handWorld.map(_ - source.hand).orElse(magnetRes.offsetFor(Dancer.Follower, Hand.Left))
            newF = applyArmSolved(r, b, source, frame, manualF, handOff, Some(seat.followerElbow - source.elbow))
          def followWrists(): Unit =
            val st = collectSites(visibleRigs)
            if moveLeader then
              applyWristFollow(Dancer.Leader, Hand.Right, lb._2, st, cleanWeights, magnetStrength, manualL.hand.isDefined)
            if moveFollower then
              applyWristFollow(Dancer.Follower, Hand.Left, fb._2, st, cleanWeights, magnetStrength, manualF.hand.isDefined)
          if moveLeader then solveLeader(None)
          if moveFollower then solveFollower(None)
          followWrists()
          var seatedSites = collectSites(visibleRigs)
          val shoulderGap = palmGap(seatedSites, AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
          val scapulaGap  = palmGap(seatedSites, AttractorSite.LeaderRightPalm, AttractorSite.FollowerLeftShoulderBlade)
          val shoulderOff = beforeShoulder >= 0 && shoulderGap > beforeShoulder + 0.003
          val scapulaOff  = beforeScapula >= 0 && scapulaGap > beforeScapula + 0.003
          // Keep the uncompensated seating as a candidate: compensation re-solves the arm IK and can move the elbow.
          final case class Cand(sites: Map[AttractorSite, Vec3], l: ShownArm, f: ShownArm, elbow: Double, ok: Boolean)
          def candidate(sites: Map[AttractorSite, Vec3]): Cand =
            val el = siteDistance(sites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
            val sh = siteDistance(sites, AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
            val sc = siteDistance(sites, AttractorSite.LeaderRightPalm, AttractorSite.FollowerLeftShoulderBlade)
            val elbowBetter = beforeElbow >= 0 && el >= 0 && el < beforeElbow - 0.001
            // Palm contacts must not get worse through elbow seating (tight tolerance keeps strength monotonic).
            val shoulderWorse = beforeShoulder >= 0 && sh > beforeShoulder + 0.003
            val scapulaWorse  = beforeScapula >= 0 && sc > beforeScapula + 0.003
            Cand(sites, newL, newF, el, elbowBetter && !shoulderWorse && !scapulaWorse)
          val plain = candidate(seatedSites)
          var best: Option[Cand] = if plain.ok then Some(plain) else None
          var plainKept: Option[(Kept, Kept)] = None
          if shoulderOff || scapulaOff then
            // Palm-position compensation: refine the wrist target by the updated palm offset so the palm stays anchored.
            val compL =
              if moveLeader && scapulaOff && manualL.hand.isEmpty then
                compensatedPalmWrist(lb._1, Dancer.Leader, Hand.Right, lb._2, seatedSites, cleanWeights)
              else None
            val compF =
              if moveFollower && shoulderOff && manualF.hand.isEmpty then
                compensatedPalmWrist(fb._1, Dancer.Follower, Hand.Left, fb._2, seatedSites, cleanWeights)
              else None
            if compL.isDefined || compF.isDefined then
              plainKept = Some((kept(lb._2), kept(fb._2)))
              if compL.isDefined then solveLeader(compL)
              if compF.isDefined then solveFollower(compF)
              followWrists()
              seatedSites = collectSites(visibleRigs)
              val comp = candidate(seatedSites)
              if comp.ok && best.forall(b => comp.elbow < b.elbow - 1e-6) then best = Some(comp)
              else if best.isDefined then
                // the uncompensated seating is the better valid candidate: restore it
                plainKept.foreach { (kl, kf) => revert(kl); revert(kf) }
                newL = plain.l
                newF = plain.f
          best match
            case Some(c) => Some((c.sites, c.l, c.f))
            case None =>
              revert(keptL)
              revert(keptF)
              None

        val canMoveF = manualF.elbow.isEmpty
        val canMoveL = manualL.elbow.isEmpty
        // A large elbow swivel can twist the forearm / hand and drag a palm off its contact. Try the full mutual
        // seat first, then progressively smaller fractions of it, then follower-only seating (full and partial).
        def partial(seat: HoldAttractors.ElbowSeat, t: Double): HoldAttractors.ElbowSeat =
          if t >= 1.0 then seat
          else
            seat.copy(
              followerElbow = f.chain.elbow.lerp(seat.followerElbow, t),
              leaderElbow = l.chain.elbow.lerp(seat.leaderElbow, t)
            )
        val fractions = Seq(1.0, 0.8, 0.6, 0.45, 0.3, 0.2)
        val keptL0 = kept(lb._2)
        val keptF0 = kept(fb._2)
        // Evaluate every candidate seating and keep the valid one with the smallest elbow gap (ties: the larger
        // fraction, i.e. the first found), so a partial seat never wins over a tighter full seat.
        final case class Attempt(seat: HoldAttractors.ElbowSeat, sites: Map[AttractorSite, Vec3], l: ShownArm, f: ShownArm, elbow: Double, keptL: Kept, keptF: Kept)
        def attempts(seat: HoldAttractors.ElbowSeat, moveLeader: Boolean, moveFollower: Boolean): Option[Attempt] =
          var best: Option[Attempt] = None
          for t <- fractions do
            val ps = partial(seat, t)
            trySeat(ps, moveLeader, moveFollower).foreach { (sites, nl, nf) =>
              val el = siteDistance(sites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
              if best.forall(b => el < b.elbow - 1e-6) then best = Some(Attempt(ps, sites, nl, nf, el, kept(lb._2), kept(fb._2)))
            }
            revert(keptL0)
            revert(keptF0)
          best.foreach { b =>
            revert(b.keptL)
            revert(b.keptF)
          }
          best
        val attempt =
          attempts(mutual, moveLeader = canMoveL, moveFollower = canMoveF)
            .orElse(if canMoveF then attempts(followerOnly, moveLeader = false, moveFollower = true) else None)
        attempt match
          case Some(Attempt(seat, sites, newL, newF, _, _, _)) =>
            shown((Dancer.Leader, Hand.Right)) = newL
            shown((Dancer.Follower, Hand.Left)) = newF
            val d = siteDistance(sites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
            lastElbowSeat = Some(seat.copy(followerElbow = newF.chain.elbow, leaderElbow = newL.chain.elbow, afterDistance = d,
              elbowAbove = newF.chain.elbow.y + 1e-6 >= HoldAttractors.leaderElbowMagnet(newL.chain).y))
          case None =>
            lastElbowSeat = Some(mutual.copy(followerElbow = f.chain.elbow, leaderElbow = l.chain.elbow, afterDistance = beforeElbow,
              elbowAbove = f.chain.elbow.y + 1e-6 >= HoldAttractors.leaderElbowMagnet(l.chain).y))

    // Pass 4: collect post-IK surface site positions only when markers are visible (computed lazily for magnetStatus).
    val activePairs = cleanWeights.filter(_._2 > 1e-4).keySet
    val drawMagnets = showMagnetMarkers && activePairs.nonEmpty
    lastVisibleRigs = visibleRigs
    val afterSites = if drawMagnets then collectSites(visibleRigs) else Map.empty[AttractorSite, Vec3]
    lastAfterSites = afterSites
    val activeSites = activePairs.flatMap(p => Seq(p.a, p.b))
    AttractorSite.All.foreach { site =>
      val m = magnetMarkers(site)
      afterSites.get(site) match
        case Some(p) if drawMagnets =>
          m.position.set(p.x, p.y, p.z)
          val engaged = activeSites.contains(site)
          val sc      = if engaged then 1.2 else 0.75
          m.scale.set(sc, sc, sc)
          m.visible = true
        case _ => m.visible = false
    }
    MagnetPair.All.foreach { pair =>
      val (line, geom) = magnetLines(pair)
      if drawMagnets && activePairs.contains(pair) then
        (afterSites.get(pair.a), afterSites.get(pair.b)) match
          case (Some(pa), Some(pb)) =>
            val attr = geom.getAttribute("position").asInstanceOf[js.Dynamic]
            attr.setXYZ(0, pa.x, pa.y, pa.z)
            attr.setXYZ(1, pb.x, pb.y, pb.z)
            attr.needsUpdate = true
            line.visible = true
          case _ => line.visible = false
      else line.visible = false
    }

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

  def hide(): Unit =
    spheres.values.foreach(_.visible = false)
    magnetMarkers.values.foreach(_.visible = false)
    magnetLines.values.foreach(_._1.visible = false)

  /** Diagnostic snapshot of live before/after magnetic contact distances (in cm), for UI and browser verification. */

  private def siteJson(sites: Map[AttractorSite, Vec3]): js.Dynamic =
    val o = js.Dynamic.literal()
    sites.foreach { (site, p) =>
      o.updateDynamic(site.id)(js.Dynamic.literal(
        x = math.rint(p.x * 1000.0) / 1000.0,
        y = math.rint(p.y * 1000.0) / 1000.0,
        z = math.rint(p.z * 1000.0) / 1000.0
      ))
    }
    o

  private def elbowSiteDistanceCm(): Double =
    (lastAfterSites.get(AttractorSite.LeaderRightUpperArmOuter), lastAfterSites.get(AttractorSite.FollowerLeftUpperArmInner)) match
      case (Some(a), Some(b)) => math.rint(a.distance(b) * 1000.0) / 10.0
      case _                  => -1.0


  private def vj(p: Vec3): js.Dynamic =
    js.Dynamic.literal(x = math.rint(p.x * 1000.0) / 1000.0, y = math.rint(p.y * 1000.0) / 1000.0, z = math.rint(p.z * 1000.0) / 1000.0)

  private def chainJson(): js.Dynamic =
    val o = js.Dynamic.literal()
    shown.foreach { case ((d, h), s) =>
      o.updateDynamic(d.toString + "-" + h.toString)(js.Dynamic.literal(
        shoulder = vj(s.chain.shoulder), elbow = vj(s.chain.elbow), hand = vj(s.chain.hand),
        srcElbow = vj(s.source.elbow), srcHand = vj(s.source.hand)
      ))
    }
    o


  private def siteDistance(sites: Map[AttractorSite, Vec3], a: AttractorSite, b: AttractorSite): Double =
    (sites.get(a), sites.get(b)) match
      case (Some(pa), Some(pb)) => pa.distance(pb)
      case _                    => -1.0

  def magnetStatus(): js.Dynamic =
    if lastAfterSites.isEmpty && lastVisibleRigs.nonEmpty then lastAfterSites = collectSites(lastVisibleRigs)
    val pairsArr = js.Array(lastMagnetResult.pairStats.map { st =>
      val liveAfter = (lastAfterSites.get(st.pair.a), lastAfterSites.get(st.pair.b)) match
        case (Some(pa), Some(pb)) => pa.distance(pb)
        case _                    => st.afterDistance
      js.Dynamic.literal(
        id = st.pair.id,
        label = st.pair.label,
        weight = math.rint(st.weight * 1000.0) / 1000.0,
        beforeCm = math.rint(st.beforeDistance * 1000.0) / 10.0,
        afterCm = math.rint(liveAfter * 1000.0) / 10.0,
        clamped = st.clamped
      )
    }*)
    val elbowJson = lastElbowSeat.map { seat =>
      js.Dynamic.literal(
        beforeCm = math.rint(seat.beforeDistance * 1000.0) / 10.0,
        afterCm = math.rint(seat.afterDistance * 1000.0) / 10.0,
        elbowAbove = seat.elbowAbove,
        followerElbowY = seat.followerElbow.y,
        leaderSiteY = seat.leaderSite.y
      )
    }.getOrElse(null)
    js.Dynamic.literal(
      sitesFound = lastBaseSites.size,
      activePairs = pairsArr,
      handDisplacementCm = math.rint(lastHandDisplacement * 1000.0) / 10.0,
      spacingDeltaCm = math.rint(lastSpacingDelta * 1000.0) / 10.0,
      elbow = elbowJson,
      sites = siteJson(lastAfterSites),
      elbowSitesCm = elbowSiteDistanceCm(),
      chains = chainJson()
    )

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
