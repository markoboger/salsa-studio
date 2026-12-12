package salsa.engine

import salsa.dsl.*

final case class ScenePose(beat: Double, count: Int, frame: Frame, leader: DancerPose, follower: DancerPose)

/** Evaluates a timeline at any (fractional) beat. Frame k is the pose exactly on beat k; between two beats
  * the feet travel with an ease-in/out so the stepping foot lands on the beat, lifted a little in between.
  */
final class TimelinePlayer(val timeline: Timeline, solver: BodySolver = SimpleBodySolver()):
  val FootLift: Double = 0.07

  def wrap(beat: Double): Double =
    val n = timeline.beats.toDouble
    ((beat % n) + n) % n

  def footPoseAt(beat: Double, dancer: Dancer): FootPose =
    val b    = wrap(beat)
    val k    = math.floor(b).toInt
    val t    = Interpolation.smoothstep(b - k)
    val from = timeline.frame(k).dancer(dancer)
    val to   = timeline.frame(k + 1).dancer(dancer)
    def foot(f: Foot): Vec3 =
      val a    = from.foot(f)
      val z    = to.foot(f)
      val lift = if (z - a).length > 1e-9 then FootLift * math.sin(math.Pi * t) else 0.0
      Vec3.floor(a.lerp(z, t), lift)
    def w(fr: DancerFrame) = if fr.weight == Foot.Right then 1.0 else 0.0
    val placement = Placement(
      from.placement.anchor.lerp(to.placement.anchor, t),
      Interpolation.lerpAngle(from.placement.yaw, to.placement.yaw, t)
    )
    FootPose(placement, foot(Foot.Left), foot(Foot.Right), Interpolation.lerp(w(from), w(to), t))

  def poseAt(beat: Double): ScenePose =
    val b = wrap(beat)
    val frame = timeline.frame(math.floor(b).toInt)
    ScenePose(
      beat,
      ClickTrack.countOf(math.floor(beat).toLong),
      frame,
      solver.solve(footPoseAt(beat, Dancer.Leader)),
      solver.solve(footPoseAt(beat, Dancer.Follower))
    )
