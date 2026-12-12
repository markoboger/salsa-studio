package salsa.web

import salsa.engine.{DancerPose, LegPose, Proportions, Vec3}
import salsa.web.three.*
import scala.scalajs.js

/** A stylised dancer built from primitives in an Object3D hierarchy whose joint names follow the Mixamo
  * skeleton (Hips, Spine, LeftUpLeg, LeftLeg, LeftFoot, ...), so a GLB rig can replace it later.
  * Local axes: x = dancer's left, y = up, z = forward (same as the engine).
  */
final class Mannequin(color: Int, skirt: Boolean):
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
  private val spine = joint("Spine")
  private val head  = joint("Head")
  root.add(hips)
  hips.add(mesh(BoxGeometry(0.3, 0.14, 0.18), body))
  hips.add(spine)
  spine.position.set(0, 0.08, 0)
  spine.add(mesh(CapsuleGeometry(0.15, 0.3, 6, 12), body, y = 0.25))
  spine.add(head)
  head.position.set(0, 0.62, 0)
  head.add(mesh(SphereGeometry(0.11, 20, 14), skin))
  head.add(mesh(BoxGeometry(0.06, 0.03, 0.04), skin, z = 0.1)) // nose shows the facing
  if skirt then hips.add(mesh(ConeGeometry(0.26, 0.42, 20), body, y = -0.14))

  private def arm(side: String, sign: Double): Unit =
    val shoulder = joint(s"${side}Arm")
    shoulder.position.set(sign * 0.2, 0.47, 0)
    shoulder.add(mesh(CapsuleGeometry(0.045, 0.22, 4, 8), body, y = -0.14))
    val fore = joint(s"${side}ForeArm")
    fore.position.set(0, -0.28, 0)
    fore.add(mesh(CapsuleGeometry(0.04, 0.2, 4, 8), skin, y = -0.13))
    shoulder.add(fore)
    shoulder.rotation.x = -0.5
    shoulder.rotation.z = sign * 0.15
    fore.rotation.x = -1.1
    spine.add(shoulder)
  arm("Left", 1)
  arm("Right", -1)

  private final class Leg(side: String):
    val upLeg = joint(s"${side}UpLeg")
    val leg   = joint(s"${side}Leg")
    val foot  = joint(s"${side}Foot")
    upLeg.add(mesh(CapsuleGeometry(0.065, Thigh - 0.1, 4, 10), body, y = -Thigh / 2))
    leg.position.set(0, -Thigh, 0)
    leg.add(mesh(CapsuleGeometry(0.05, Shin - 0.08, 4, 10), body, y = -Shin / 2))
    foot.position.set(0, -Shin, 0)
    foot.add(mesh(BoxGeometry(0.09, 0.06, 0.24), shoe, y = -0.04, z = 0.06))
    upLeg.add(leg)
    leg.add(foot)
    root.add(upLeg)

    private val down = Vector3(0, -1, 0)
    private val dir  = Vector3()
    private val q1   = Quaternion()
    private val q2   = Quaternion()

    private def unit(a: Vec3, b: Vec3): Vector3 = { val d = (b - a).normalized; dir.set(d.x, d.y, d.z) }

    def update(p: LegPose): Unit =
      upLeg.position.set(p.hip.x, p.hip.y, p.hip.z)
      q1.setFromUnitVectors(down, unit(p.hip, p.knee))
      upLeg.quaternion.copy(q1)
      q2.setFromUnitVectors(down, unit(p.knee, p.ankle))
      // child rotation = parent^-1 * world
      leg.quaternion.copy(q1).invert().multiply(q2)
      foot.quaternion.copy(q2).invert() // keep the foot flat on the floor

  private val left  = Leg("Left")
  private val right = Leg("Right")

  def update(pose: DancerPose): Unit =
    root.position.set(pose.placement.anchor.x, 0, pose.placement.anchor.z)
    root.rotation.y = pose.placement.yaw
    hips.position.set(pose.pelvis.x, pose.pelvis.y, pose.pelvis.z)
    hips.rotation.z = (pose.weightOnRight - 0.5) * 0.12 // a hint of hip motion
    left.update(pose.leftLeg)
    right.update(pose.rightLeg)
