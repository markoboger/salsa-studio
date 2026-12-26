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

  private val magnetRoot = Group()
  magnetRoot.name = "HoldMagnetMarkers"
  scene.add(magnetRoot)

  private val magnetMarkers = scala.collection.mutable.Map.empty[AttractorSite, Mesh]
  private val magnetLines   = scala.collection.mutable.Map.empty[MagnetPair, (Object3D, BufferGeometry)]
  private var lastMagnetResult: MagnetSolveResult = MagnetSolveResult.Empty
  private var lastBaseSites: Map[AttractorSite, Vec3] = Map.empty
  private var lastAfterSites: Map[AttractorSite, Vec3] = Map.empty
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
        b.upper.updateMatrixWorld(true)
        baseArms((d, side)) = (r, b, chainOf(r, b), frame)

    var visibleRigs = rigs.toMap
    var baseSites   = collectSites(visibleRigs)
    lastBaseSites   = baseSites

    def solveNow(sites: Map[AttractorSite, Vec3], arms: Map[(Dancer, Hand), ArmChain]): MagnetSolveResult =
      if magnetWeights.nonEmpty && magnetStrength > 1e-6 then
        HoldAttractors.solve(sites, arms, magnetWeights, magnetStrength)
      else MagnetSolveResult.Empty

    var magnetRes = solveNow(baseSites, baseArms.view.mapValues(_._3).toMap)
    val displacement = HoldAttractors.maxHandDisplacement(magnetRes)
    val spacing = HoldAttractors.spacingDelta(displacement, autoSpacing && magnetSettingsEnabled(magnetWeights))
    lastHandDisplacement = displacement
    lastSpacingDelta = spacing
    if spacing > 1e-5 then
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

    for ((d, side), (r, b, source, frame)) <- baseArms do
      val solved = applyArmSolved(r, b, source, frame, e.at(fig, d, side, t), magnetRes.offsetFor(d, side))
      shown((d, side)) = solved

    lastElbowSeat = None
    val elbowW = magnetWeights.getOrElse(MagnetPair.ElbowUpperArm, 0.0) * magnetStrength
    if elbowW > 1e-4 then
      for
        l <- shown.get((Dancer.Leader, Hand.Right))
        f <- shown.get((Dancer.Follower, Hand.Left))
        fb <- baseArms.get((Dancer.Follower, Hand.Left))
      do
        val seat = HoldAttractors.seatFollowerElbow(l.chain, f.chain, elbowW)
        lastElbowSeat = Some(seat)
        val manual = e.at(fig, Dancer.Follower, Hand.Left, t)
        if manual.elbow.isEmpty then
          val (r, b, source, frame) = fb
          val keptUpper = quatOf(b.upper)
          val keptFore = quatOf(b.fore)
          val beforeSites = collectSites(visibleRigs)
          val beforeElbow = siteDistance(beforeSites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
          val beforeShoulder = siteDistance(beforeSites, AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
          // The first IK pass already turned these bones; restore the animated base so the second
          // solve rotates from the source pose instead of compounding the first rotation.
          restoreBase(b.upper)
          restoreBase(b.fore)
          b.upper.updateMatrixWorld(true)
          val elbowOffset = seat.followerElbow - source.elbow
          val again = applyArmSolved(r, b, source, frame, manual, magnetRes.offsetFor(Dancer.Follower, Hand.Left), Some(elbowOffset))
          val seatedSites = collectSites(visibleRigs)
          val seatedElbow = siteDistance(seatedSites, AttractorSite.LeaderRightUpperArmOuter, AttractorSite.FollowerLeftUpperArmInner)
          val seatedShoulder = siteDistance(seatedSites, AttractorSite.FollowerLeftPalm, AttractorSite.LeaderRightShoulder)
          val elbowWorse = beforeElbow >= 0 && seatedElbow > beforeElbow + 0.005
          val shoulderWorse = beforeShoulder >= 0 && seatedShoulder > beforeShoulder + 0.02
          if elbowWorse || shoulderWorse then
            b.upper.quaternion.set(keptUpper._1, keptUpper._2, keptUpper._3, keptUpper._4)
            b.fore.quaternion.set(keptFore._1, keptFore._2, keptFore._3, keptFore._4)
            b.upper.updateMatrixWorld(true)
            shown((Dancer.Follower, Hand.Left)) = f
            lastElbowSeat = Some(seat.copy(followerElbow = f.chain.elbow, afterDistance = beforeElbow, elbowAbove = f.chain.elbow.y + 1e-6 >= seat.leaderSite.y))
          else shown((Dancer.Follower, Hand.Left)) = again

    // Pass 4: collect post-IK surface site positions and update visual markers.
    val afterSites = collectSites(visibleRigs)
    lastAfterSites = afterSites

    val activePairs = magnetWeights.filter(_._2 > 1e-4).keySet
    val drawMagnets = showMagnetMarkers && activePairs.nonEmpty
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
