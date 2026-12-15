package salsa.web

import salsa.dsl.Foot
import salsa.dsl.Hand
import salsa.engine.{ArmPose, ArmProportions, BodyMotion, DancerPose, FloorGrid, HipMotion, FootModel, HeelState, LegPose, LegSolver, Proportions, TorsoModel, TorsoShape, Vec3}
import salsa.web.three.*
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** three.js CapsuleGeometry with its heightSegments parameter (rings along the straight middle section), which the
  * shared facade does not expose: the belly bends along these rings.
  */
@js.native
@JSImport("three", "CapsuleGeometry")
private[web] class CapsuleGeometryH(radius: Double, length: Double, capSegments: Int, radialSegments: Int, heightSegments: Int)
    extends BufferGeometry

object Mannequin:
  /** Rings along the straight middle of the upper torso capsule, so it can bend smoothly with the hips' forward/back follow. */
  val TorsoHeightSegments: Int = 15
  /** Height of the upper torso mesh centre above the pelvis (TorsoModel: it sits on the belly sphere). */
  val TorsoSpineHeight: Double = TorsoModel.UpperCenterY

/** A stylised dancer built from primitives in an Object3D hierarchy whose joint names follow the Mixamo
  * skeleton (Hips, Spine, LeftUpLeg, LeftLeg, LeftFoot, ...), so a GLB rig can replace it later.
  * Local axes: x = dancer's left, y = up, z = forward (same as the engine).
  */
final class Mannequin(color: Int, skirt: Boolean, torsoShape: TorsoShape = TorsoShape.Leader):
  import Proportions.*

  private def mat(c: Int) = MeshStandardMaterial(js.Dynamic.literal(color = c, roughness = 0.55, metalness = 0.05))
  private val body = mat(color)
  private val skin = mat(0xe0b89a)
  private val shoe = mat(0x222222)

  private def joint(name: String): Object3D = { val o = Object3D(); o.name = name; o }
  private def mesh(g: BufferGeometry, m: Material, x: Double = 0, y: Double = 0, z: Double = 0): Mesh =
    val me = Mesh(g, m); me.position.set(x, y, z); me.castShadow = true; me

  val root: Group = { val g = Group(); g.name = "Root"; g }
  private val hips = joint("Hips")
  /** The torso hangs from this joint, which only travels forward/back with the hips while dancing (see HipMotion). */
  private val torsoRoot = joint("TorsoRoot")
  private val spine = joint("Spine")
  private val head  = joint("Head")
  root.add(hips)
  root.add(torsoRoot)
  hips.add(mesh(BoxGeometry(0.3, 0.14, 0.18), body))
  // The torso in two parts plus a neck (TorsoModel): the belly, a sphere of about head size in the body colour that sinks
  // a little into the hips, and the upper torso on top of it. The upper torso hangs on its own joint ("Spine") at the
  // belly centre and carries the shoulders, the neck and the head; upperTilt turns it forward/back about that joint.
  private val bellyMesh = mesh(SphereGeometry(TorsoModel.BellyRadius, 20, 14), body, y = TorsoModel.BellyCenterY)
  torsoRoot.add(bellyMesh)
  torsoRoot.add(spine)
  spine.position.set(0, TorsoModel.BellyCenterY, 0)
  // the upper torso: the capsule of radius 0.15 scaled in x (width) and z (depth) to the dancer's TorsoShape (oval) and in y
  // to TorsoModel.UpperScaleY (shorter, with a flatter top where the arms hang)
  private val torsoGeometry = CapsuleGeometryH(TorsoShape.CapRadius, TorsoModel.UpperLength, 6, 12, Mannequin.TorsoHeightSegments)
  private val torsoMesh = mesh(torsoGeometry, body, y = TorsoModel.relative(TorsoModel.UpperCenterY))
  torsoMesh.scale.set(torsoShape.halfWidth / TorsoShape.CapRadius, TorsoModel.UpperScaleY, torsoShape.halfDepth / TorsoShape.CapRadius)
  spine.add(torsoMesh)
  // graded forward/back follow (HipMotion.BellyExtraForwardShare / ShoulderExtraForwardShare): the rest vertices of the
  // upper torso capsule, and the height of each above the pelvis (mesh centre TorsoSpineHeight, scaled by UpperScaleY)
  private val torsoPositions = torsoGeometry.getAttribute("position")
  private val torsoRest: Array[(Double, Double, Double)] =
    Array.tabulate(torsoPositions.count)(i => (torsoPositions.getX(i), torsoPositions.getY(i), torsoPositions.getZ(i)))
  private val torsoZScale = torsoShape.halfDepth / TorsoShape.CapRadius
  // the neck: a small cylinder in the skin colour from inside the upper torso up into the head
  private val neckMesh = mesh(
    CylinderGeometry(TorsoModel.NeckRadius, TorsoModel.NeckRadius, TorsoModel.NeckLength, 14, 1, false, 0, 2 * math.Pi),
    skin, y = TorsoModel.relative(TorsoModel.NeckCenterY))
  spine.add(neckMesh)
  // the shoulders (TorsoModel): flat caps from the lower torso top out to the arm roots, and a deltoid around each arm root
  // (the arm chain's shoulder joint lies inside it), so the arms stay attached while the torso top sits lower
  for sign <- Seq(1.0, -1.0) do
    val cap = TorsoModel.shoulderCap(torsoShape, sign)
    val capMesh = mesh(SphereGeometry(1.0, 20, 12), body, x = cap.center.x, y = TorsoModel.relative(cap.center.y), z = cap.center.z)
    capMesh.scale.set(cap.radii.x, cap.radii.y, cap.radii.z)
    spine.add(capMesh)
    val d = TorsoModel.deltoidCenter(sign)
    spine.add(mesh(SphereGeometry(TorsoModel.DeltoidRadius, 16, 12), body, x = d.x, y = TorsoModel.relative(d.y), z = d.z))
  spine.add(head)
  head.position.set(0, TorsoModel.relative(TorsoModel.HeadY), 0)
  head.add(mesh(SphereGeometry(TorsoModel.HeadRadius, 20, 14), skin))

  /** Forward (+) / back (-) tilt of the upper torso about the belly centre (radians); 0 keeps it upright (TorsoModel.tilted). */
  var upperTilt: Double = 0.0
  if skirt then
      import salsa.engine.SkirtDimensions.*
      // oval top ring (SkirtTopHalfWidth x SkirtTopHalfDepth) blending into the circular hem; child of the hips, so it moves and turns with them
      // the shorter skirt (SkirtLengthShare): the same cone cut off higher; its top ring stays where it was
      val skirtGeometry = CylinderGeometry(SkirtTopRadius, SkirtHemRadius, SkirtLength, SkirtSegments, 1, false, 0, 2 * math.Pi)
      val skirtPositions = skirtGeometry.getAttribute("position")
      for i <- 0 until skirtPositions.count do
        val (x, y, z) = shortOvalVertex(skirtPositions.getX(i), skirtPositions.getY(i), skirtPositions.getZ(i))
        skirtPositions.setXYZ(i, x, y, z)
      skirtPositions.needsUpdate = true
      skirtGeometry.computeVertexNormals()
      hips.add(mesh(skirtGeometry, body, y = -0.14 + SkirtCentreRaise))

  private val armJoints = scala.collection.mutable.Map.empty[String, (Object3D, Object3D)]

  private def arm(side: String, sign: Double): Unit =
    val shoulder = joint(s"${side}Arm")
    shoulder.position.set(sign * ArmProportions.ShoulderHalfWidth, TorsoModel.relative(TorsoModel.ShoulderHeight), 0)
    shoulder.add(mesh(CapsuleGeometry(ArmProportions.ArmThickness / 2, 0.22, 4, 8), body, y = -0.14))
    val fore = joint(s"${side}ForeArm")
    fore.position.set(0, -0.28, 0)
    fore.add(mesh(CapsuleGeometry(0.04, 0.2, 4, 8), skin, y = -0.13))
    // hand: the forearm mesh ends at the wrist (0.27 m from the elbow); the IK's hand point is HandLength further
    // on, so without this the drawn arm ends stop short of the joined-hand point
    fore.add(mesh(SphereGeometry(0.04, 12, 10), skin, y = -(ArmProportions.Forearm + ArmProportions.HandLength / 2)))
    shoulder.add(fore)
    shoulder.rotation.x = -0.5
    shoulder.rotation.z = sign * 0.15
    fore.rotation.x = -1.1
    spine.add(shoulder)
    armJoints(side) = (shoulder, fore)
  arm("Left", 1)
  arm("Right", -1)

  private final class Leg(side: String):
    val upLeg = joint(s"${side}UpLeg")
    val leg   = joint(s"${side}Leg")
    val foot  = joint(s"${side}Foot")
    private val heelPivot = joint(s"${side}Heel")
    upLeg.add(mesh(CapsuleGeometry(0.065, Thigh - 0.1, 4, 10), body, y = -Thigh / 2))
    leg.position.set(0, -Thigh, 0)
    leg.add(mesh(CapsuleGeometry(0.05, Shin - 0.08, 4, 10), body, y = -Shin / 2))
    foot.position.set(0, -Shin, 0)
    // foot in two halves (FootModel): the front half is a semicircle plate, flat on the floor, rounded toward the
    // toe, its straight edge at the ball line; the rear half (heel) hangs on a pivot on the ball line at the sole
    // and tilts up about it when the heel is raised.
    import FootModel.*
    private val frontHalf = mesh(
      CylinderGeometry(FrontRadius, FrontRadius, Height, 24, 1, false, -math.Pi / 2, math.Pi),
      shoe, y = -BottomBelowAnkle + Height / 2, z = BallZ)
    foot.add(frontHalf)
    // the front plate reaches back to the crease, CreaseBack behind the ball line (Marko, 18:28)
    private val frontToCrease = mesh(BoxGeometry(Width, Height, CreaseBack), shoe,
      y = -BottomBelowAnkle + Height / 2, z = (BallZ + CreaseZ) / 2)
    foot.add(frontToCrease)
    // the heel part hangs on a pivot at the crease on the sole and tilts up about it when the heel is raised
    heelPivot.position.set(0, -BottomBelowAnkle, CreaseZ)
    heelPivot.add(mesh(BoxGeometry(Width, Height, CreaseToHeel), shoe, y = Height / 2, z = -CreaseToHeel / 2))
    foot.add(heelPivot)
    upLeg.add(leg)
    leg.add(foot)
    root.add(upLeg)

    private val down = Vector3(0, -1, 0)
    private val dir  = Vector3()
    private val q1   = Quaternion()
    private val q2   = Quaternion()
    private val q3   = Quaternion()
    private val up   = Vector3(0, 1, 0)

    private def unit(a: Vec3, b: Vec3): Vector3 = { val d = (b - a).normalized; dir.set(d.x, d.y, d.z) }

    def update(p: LegPose, heelAngle: Double = 0.0, footYaw: Double = 0.0): Unit =
      heelPivot.rotation.x = heelAngle
      // Raised heel: the heel part turns about the crease, so the ankle rises and moves towards the crease
      // (FootModel.ankleOffset). The shin follows that ankle (knee re-solved, hip fixed), the ankle joint and the
      // heel pivot move with it, and the front plate (ball and toes) is moved back onto the floor.
      val off = FootModel.ankleOffset(heelAngle)
      val (knee, ankle) =
        if off == Vec3.Zero then (p.knee, p.ankle)
        else
          val a = p.ankle + off
          (LegSolver.solve(p.hip, a, Thigh, Shin, Vec3(0, 0, 1)).knee, a)
      upLeg.position.set(p.hip.x, p.hip.y, p.hip.z)
      q1.setFromUnitVectors(down, unit(p.hip, knee))
      upLeg.quaternion.copy(q1)
      q2.setFromUnitVectors(down, unit(knee, ankle))
      // child rotation = parent^-1 * world
      leg.quaternion.copy(q1).invert().multiply(q2)
      foot.quaternion.copy(q2).invert() // keep the foot flat on the floor
      if footYaw != 0.0 then foot.quaternion.multiply(q3.setFromAxisAngle(up, footYaw)) // pivot on the ball (Damenrechtsdrehung)
      frontHalf.position.set(0, -BottomBelowAnkle + Height / 2 - off.y, BallZ - off.z)
      frontToCrease.position.set(0, -BottomBelowAnkle + Height / 2 - off.y, (BallZ + CreaseZ) / 2 - off.z)
      heelPivot.position.set(0, -BottomBelowAnkle - off.y, CreaseZ - off.z)

  /** Drives a shoulder and forearm joint from a solved arm pose (dancer-local, same frame as the spine's
    * children apart from the hip sway, which is ignored). A free arm keeps its rest pose.
    */
  private final class Arm(side: String):
    private val (shoulder, fore) = armJoints(side)
    private val restShoulder = Quaternion().copy(shoulder.quaternion)
    private val restFore     = Quaternion().copy(fore.quaternion)
    private val down = Vector3(0, -1, 0)
    private val dir  = Vector3()
    private val q1   = Quaternion()
    private val q2   = Quaternion()
    private val q0   = Quaternion()

    private def unit(a: Vec3, b: Vec3): Vector3 = { val d = (b - a).normalized; dir.set(d.x, d.y, d.z) }

    def update(p: Option[ArmPose]): Unit = p match
      case Some(a) =>
        q1.setFromUnitVectors(down, unit(a.shoulder, a.elbow))
        // the shoulder hangs on the upper torso joint: undo its tilt so the solved arm keeps its direction (identity at tilt 0)
        shoulder.quaternion.copy(q0.copy(spine.quaternion).invert()).multiply(q1)
        q2.setFromUnitVectors(down, unit(a.elbow, a.wrist))
        fore.quaternion.copy(q1).invert().multiply(q2)
      case None =>
        shoulder.quaternion.copy(restShoulder)
        fore.quaternion.copy(restFore)

  private val leftArm  = Arm("Left")
  private val rightArm = Arm("Right")

  private val left  = Leg("Left")
  private val right = Leg("Right")

  def update(pose: DancerPose): Unit =
    root.position.set(pose.placement.anchor.x, 0, pose.placement.anchor.z)
    root.rotation.y = pose.placement.yaw
    // the drawn torso (belly, upper torso, head, arms) hangs from the pelvis reference moved by torsoOffset: it travels
    // forward/back with the hips (symmetric about the rest stance, DancerPose.torsoOffset)
    val t0 = pose.pelvis + pose.torsoOffset
    torsoRoot.position.set(t0.x, t0.y, t0.z)
    val hz = pose.hipOffset.z
    // the belly follows the hips' forward/back offset in full: every vertex of the torso capsule moves forward/back by
    // HipMotion.upperBodyExtraFor (full in the belly, blending to nothing at the shoulder line); pure function of the pose
    for i <- torsoRest.indices do
      val (x, y, z) = torsoRest(i)
      val extra     = HipMotion.upperBodyExtraFor(hz, Mannequin.TorsoSpineHeight + y * TorsoModel.UpperScaleY)
      torsoPositions.setXYZ(i, x, y, z + extra / torsoZScale)
    torsoPositions.needsUpdate = true
    torsoGeometry.computeVertexNormals() // the bent belly/chest shades as bent, so the follow is visible
    // the head travels with the upper torso: the shoulders' travel plus a little (HipMotion.HeadExtraForwardShare), forward/back only
    head.position.set(0, TorsoModel.relative(TorsoModel.HeadY), HipMotion.headExtraFor(hz))
    // the belly is coupled tightly to the hips' sideways swing and rotation (BodyMotion), and follows their forward/back offset
    val belly = BodyMotion.bellyOffset(pose)
    bellyMesh.position.set(belly.x, TorsoModel.BellyCenterY, HipMotion.upperBodyExtraFor(hz, TorsoModel.BellyCenterY))
    bellyMesh.rotation.y = BodyMotion.bellyYaw(pose)
    neckMesh.position.z = (HipMotion.upperBodyExtraFor(hz, TorsoModel.NeckCenterY) + HipMotion.headExtraFor(hz)) / 2
    // the upper torso sways and turns along by a small damped share of the hips (BodyMotion), and can tilt (upperTilt)
    spine.position.set(BodyMotion.upperSway(pose).x, TorsoModel.BellyCenterY, 0)
    spine.rotation.x = upperTilt
    spine.rotation.y = BodyMotion.upperYaw(pose)
    val h = pose.hips
    hips.position.set(h.x, h.y, h.z)
    hips.rotation.y = pose.hipYaw
    hips.rotation.z = pose.hipRoll // Koordination: the weighted hip up, the other side down (HipTilt); the torso stays level
    left.update(pose.leftLeg, pose.heelAngle(Foot.Left), pose.leftFootYaw)
    right.update(pose.rightLeg, pose.heelAngle(Foot.Right), pose.rightFootYaw)
    // the arms hang from the drawn shoulders and reach the same hands (BodyMotion.arm: re-solved, hands unchanged)
    leftArm.update(BodyMotion.arm(pose, Hand.Left))
    rightArm.update(BodyMotion.arm(pose, Hand.Right))
