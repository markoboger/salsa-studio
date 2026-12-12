package salsa.engine

/** Where the mannequin's drawn arm ends. The forearm mesh ends at the wrist; the hand mesh (a sphere centred
  * halfway between wrist and the IK hand point, see Mannequin.scala) reaches the hand point.
  */
object RenderedArm:
  /** End of the drawn forearm, before the hand mesh was added. */
  def forearmEnd(a: ArmPose): Vec3 = a.wrist
  /** Outermost point of the drawn hand in the direction from the elbow through the wrist. */
  def handEnd(a: ArmPose): Vec3 = a.wrist + (a.hand - a.wrist).normalized * ArmProportions.HandLength
