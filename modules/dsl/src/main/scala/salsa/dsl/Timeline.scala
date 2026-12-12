package salsa.dsl

/** Target state of one dancer at one beat. Feet are dancer-local (x = left, z = forward). */
final case class DancerFrame(placement: Placement, left: Vec2, right: Vec2, weight: Foot, step: Option[Step]):
  def foot(f: Foot): Vec2       = if f == Foot.Left then left else right
  def worldFoot(f: Foot): Vec2 = placement.toWorld(foot(f))

/** Targets for both dancers at one beat; count is the 1-based count in the 8-count. */
final case class Frame(
    beat: Int,
    count: Int,
    position: Position,
    holds: Set[HandHold],
    leader: DancerFrame,
    follower: DancerFrame
):
  def dancer(d: Dancer): DancerFrame = if d == Dancer.Leader then leader else follower

/** The compiled form of a figure: one frame per beat. The timeline is cyclic, so the frame after the
  * last one is frame 0 again (figures start and end with the feet together).
  */
final case class Timeline(figureName: String, timing: Timing, frames: Vector[Frame]):
  def beats: Int             = frames.size
  def frame(beat: Int): Frame = frames(Math.floorMod(beat, frames.size))

object Timeline:
  /** Length of a break step in metres. */
  val StepLength: Double = 0.28
  /** Lateral distance of each foot from the dancer's centre line in metres. */
  val HalfStance: Double = 0.11

  def home(foot: Foot): Vec2 = Vec2(foot.lateralSign * HalfStance, 0)

  /** Where a foot ends up after a step, given where it was. */
  def target(step: Step, current: Vec2): Vec2 =
    val lat = step.foot.lateralSign * HalfStance
    step.move match
      case Move.Forward             => Vec2(lat, StepLength)
      case Move.Back                => Vec2(lat, -StepLength)
      case Move.Side                => Vec2(lat + step.foot.lateralSign * StepLength, 0)
      case Move.Replace             => current
      case Move.Close | Move.InPlace => home(step.foot)

  private final case class FeetState(left: Vec2, right: Vec2, weight: Foot):
    def apply(step: Step): FeetState = step.foot match
      case Foot.Left  => copy(left = target(step, left), weight = Foot.Left)
      case Foot.Right => copy(right = target(step, right), weight = Foot.Right)

  private def start(weight: Foot) = FeetState(home(Foot.Left), home(Foot.Right), weight)

  /** Validates the figure and compiles it for the given timing. */
  def compile(figure: Figure, timing: Timing = Timing.On1): Either[List[ValidationError], Timeline] =
    Validation.validate(figure) match
      case Nil    => Right(build(figure, timing))
      case errors => Left(errors)

  def compileOrThrow(figure: Figure, timing: Timing = Timing.On1): Timeline =
    compile(figure, timing).fold(errs => throw IllegalArgumentException(errs.map(_.message).mkString("\n")), identity)

  private def build(figure: Figure, timing: Timing): Timeline =
    val leaderStart   = start(Validation.LeaderStartWeight)
    val followerStart = start(Validation.LeaderStartWeight.other)
    val raw = figure.slots
      .scanLeft((leaderStart, followerStart, Option.empty[(Segment, Option[Step], Option[Step])])) {
        case ((l, f, _), (seg, s: Step)) =>
          val fs = seg.position.followerRule(s)
          (l(s), f(fs), Some((seg, Some(s), Some(fs))))
        case ((l, f, _), (seg, Pause)) => (l, f, Some((seg, None, None)))
      }
      .collect { case (l, f, Some((seg, ls, fs))) => (seg, l, ls, f, fs) }
    val off     = timing.offset % raw.size
    val shifted = if off == 0 then raw else raw.takeRight(off) ++ raw.dropRight(off)
    val frames = shifted.zipWithIndex.map { case ((seg, l, ls, f, fs), i) =>
      Frame(
        beat = i,
        count = i % 8 + 1,
        position = seg.position,
        holds = seg.holds,
        leader = DancerFrame(seg.position.placement(Dancer.Leader), l.left, l.right, l.weight, ls),
        follower = DancerFrame(seg.position.placement(Dancer.Follower), f.left, f.right, f.weight, fs)
      )
    }
    Timeline(figure.name, timing, frames)
