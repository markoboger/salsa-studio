package salsa.engine

/** Whether the heel (rear half) of a foot rests on the floor or is raised, the dancer standing on the ball. */
enum HeelState:
  case Flat, Raised

  def label: String = this match
    case Flat   => "Heels flat"
    case Raised => "On balls"

object HeelState:
  def parse(s: String): Option[HeelState] = values.find(_.toString == s)

/** Heel state of the left and right foot of one dancer. */
final case class FootHeels(left: HeelState = HeelState.Flat, right: HeelState = HeelState.Flat):
  def apply(foot: salsa.dsl.Foot): HeelState = if foot == salsa.dsl.Foot.Left then left else right
  def both(s: HeelState): FootHeels = FootHeels(s, s)
  /** The common state if both feet agree (for a per-dancer control). */
  def common: Option[HeelState] = if left == right then Some(left) else None

object FootHeels:
  val Flat: FootHeels = FootHeels()

/** The heel angles (radians, 0 = flat) of the left and right foot of one dancer at one moment. */
final case class HeelAngles(left: Double, right: Double):
  def apply(foot: salsa.dsl.Foot): Double = if foot == salsa.dsl.Foot.Left then left else right

object HeelAngles:
  val Flat: HeelAngles = HeelAngles(0.0, 0.0)
  /** The angles of two heel states (raised = RaiseAngleRad). */
  def of(h: FootHeels): HeelAngles = HeelAngles(FootModel.angle(h.left), FootModel.angle(h.right))

/** Heel states of both dancers. */
final case class CoupleHeels(leader: FootHeels = FootHeels.Flat, follower: FootHeels = FootHeels.Flat):
  def of(d: salsa.dsl.Dancer): FootHeels = if d == salsa.dsl.Dancer.Leader then leader else follower
  def updated(d: salsa.dsl.Dancer, h: FootHeels): CoupleHeels =
    if d == salsa.dsl.Dancer.Leader then copy(leader = h) else copy(follower = h)

object CoupleHeels:
  val Flat: CoupleHeels = CoupleHeels()

/** A foot in two halves, split at the ball line (foot-local, relative to the ankle: z forward, y up).
  *  - Front half: ball of the foot and toes, always flat on the floor, a semicircle of radius half the shoe width,
  *    rounded toward the toe; its straight edge is the ball line.
  *  - Rear half: the heel, from the heel end to the ball line; flat, or tilted up about the ball line.
  *
  * Ball line: the semicircle's radius is half the shoe width (0.045 m), so the ball line lies one radius behind the
  * toe tip: 0.18 - 0.045 = 0.135 m in front of the ankle. That keeps the footprint exactly as long and wide as the
  * old shoe box (heel -0.06, toe +0.18, width 0.09), so FloorGrid and the foot-placement logic see the same outline.
  * The ankle (z = 0) lies in the rear half, 0.135 m behind the ball line.
  */
object FootModel:
  val Length: Double    = FloorGrid.FootLength
  val Width: Double     = CoupleShift.ShoeWidth
  val Height: Double    = 0.06
  /** Shoe centre and bottom relative to the ankle joint (the old box sat at y = -0.04 with height 0.06). */
  val BottomBelowAnkle: Double = Proportions.AnkleHeight
  val HeelZ: Double     = CoupleShift.HeelZ
  val ToeZ: Double      = CoupleShift.ToeZ

  /** Radius of the front semicircle. */
  val FrontRadius: Double = Width / 2
  /** Ball line, relative to the ankle. */
  val BallZ: Double = ToeZ - FrontRadius
  /** Length of the rear half, heel end to ball line. */
  val HeelLength: Double = BallZ - HeelZ
  /** Distance from the ankle to the ball line. */
  val AnkleToBall: Double = BallZ

  /** Tilt of the raised heel about the ball line. */
  val RaiseAngleDeg: Double = 22.0
  val RaiseAngleRad: Double = math.toRadians(RaiseAngleDeg)

  def angle(s: HeelState): Double = if s == HeelState.Raised then RaiseAngleRad else 0.0

  /** Height of the heel end (bottom) above the floor. */
  def heelLift(s: HeelState): Double = HeelLength * math.sin(angle(s))

  /** How far the ankle rises when the heel is raised (it turns with the rear half about the ball line). */
  def ankleRise(s: HeelState): Double = AnkleToBall * math.sin(angle(s))

  /** How far the ankle moves back (towards the heel) when the heel is raised. */
  def ankleBack(s: HeelState): Double = AnkleToBall * (1 - math.cos(angle(s)))

  /** Height of the front half's lowest point above the floor: always 0. */
  def frontBottom(s: HeelState): Double = 0.0

  /** Footprint on the floor, relative to the ankle: (heel z, toe z, half width). Unchanged by the heel state,
    * because the front half stays on the floor and the raised heel only leaves the floor upwards.
    */
  def footprint(s: HeelState = HeelState.Flat): (Double, Double, Double) = (HeelZ, ToeZ, Width / 2)

  /** The crease (toe joint) where the heel part bends up when the heel lifts. Marko, 18:28: it sits a bit further back
    * than the ball line: CreaseBack behind BallZ. Rendering only (Mannequin); BallZ and the footprint stay as they are.
    */
  val CreaseBack: Double = 0.02
  val CreaseZ: Double    = BallZ - CreaseBack
  /** Distance from the ankle to the crease. */
  val AnkleToCrease: Double = CreaseZ
  /** Length of the heel part, heel end to crease. */
  val CreaseToHeel: Double = CreaseZ - HeelZ

  /** Where the ankle joint is while the heel part is turned up by the angle a (radians), relative to the ankle joint with
    * the foot flat (foot-local, y up, z forward): the heel part turns about the crease on the floor, so the ankle, which is
    * BottomBelowAnkle above the floor and AnkleToCrease behind the crease, rises and moves forward towards the crease.
    * Zero when flat. The shin follows this ankle, so the raised heel part no longer turns up into the shin.
    */
  def ankleOffset(a: Double): Vec3 =
    val h  = BottomBelowAnkle
    val dz = AnkleToCrease
    if a == 0.0 then Vec3.Zero
    else
      val (sn, cs) = (math.sin(a), math.cos(a))
      // rotate (y, z) = (h, -dz) about the crease on the floor by +a (heel up), then back to the ankle frame
      val y = cs * h + sn * dz
      val z = sn * h - cs * dz
      Vec3(0.0, y - h, z + dz)

  def ankleOffset(s: HeelState): Vec3 = ankleOffset(angle(s))

  /** Height of the heel end (bottom) above the floor when the heel part turns about the crease. */
  def creaseHeelLift(s: HeelState): Double = CreaseToHeel * math.sin(angle(s))

  // --- heel timing (Marko, 18:40/18:41) ---------------------------------------------------------------------------

  /** Smooth ease 0..1 (smoothstep), zero slope at both ends: no snap. */
  private def ease(u: Double): Double =
    val c = math.max(0.0, math.min(1.0, u))
    c * c * (3 - 2 * c)

  /** The heel raise angle (radians) of the planted foot while the other foot steps, by the progress of that step
    * (0 = the step starts, 1 = it lands): flat for the first half (progress <= 0.5), then eased smoothly up to the full
    * RaiseAngleRad (22 degrees) exactly at the landing. Pure; continuous and monotonic.
    */
  def heelRaiseAngle(stepProgress: Double): Double =
    if stepProgress <= 0.5 then 0.0 else RaiseAngleRad * ease((stepProgress - 0.5) / 0.5)

  /** The heel angle (radians) of a raised foot while the dancer makes the half step back to base, by the progress of
    * that return step: held at the full angle for the first half, then eased smoothly down so that it is exactly flat
    * when the return step lands (progress 1.0). Pure; continuous and monotonic (falling).
    */
  def heelLowerAngle(stepProgress: Double): Double = RaiseAngleRad - heelRaiseAngle(stepProgress)
