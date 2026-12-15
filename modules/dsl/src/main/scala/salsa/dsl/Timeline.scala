package salsa.dsl

/** Target state of one dancer at one beat. Feet are dancer-local (x = left, z = forward). contact: which part of the
  * stepping foot touches the floor on this beat (Figure.withContact; Whole unless annotated; only meaningful with a step).
  */
final case class DancerFrame(placement: Placement, left: Vec2, right: Vec2, weight: Foot, step: Option[Step], contact: FootContact = FootContact.Whole):
  def foot(f: Foot): Vec2       = if f == Foot.Left then left else right
  def worldFoot(f: Foot): Vec2 = placement.toWorld(foot(f))

/** Targets for both dancers at one beat; count is the 1-based count in the 8-count. */
final case class Frame(
    beat: Int,
    count: Int,
    position: Position,
    holds: Holds,
    leader: DancerFrame,
    follower: DancerFrame
):
  def dancer(d: Dancer): DancerFrame = if d == Dancer.Leader then leader else follower

/** The compiled form of a figure: one frame per beat. The timeline is cyclic, so the frame after the
  * last one is frame 0 again (figures start and end with the feet together).
  */
final case class Timeline(figureName: String, timing: Timing, frames: Vector[Frame]):
  def beats: Int             = frames.size

  /** The frame after count 8 (the end of the 8-count): where the figure is at rest in its stance. With On1 it is the
    * last frame; with On2 the whole step is shifted by one count, so it is frame 0.
    */
  def restFrame: Int = Math.floorMod(frames.size - 1 + timing.offset, frames.size)
  def frame(beat: Int): Frame = frames(Math.floorMod(beat, frames.size))

object Timeline:
  /** Length of a break step in metres. */
  val StepLength: Double = 0.28
  /** Lateral distance of each foot from the dancer's centre line in metres. */
  val HalfStance: Double = 0.11

  /** One grid cell of the floor grid in metres (GridHelper cell = one foot length, see engine FloorGrid). */
  val CellSize: Double = 0.24

  def home(foot: Foot): Vec2 = Vec2(foot.lateralSign * HalfStance, 0)

  /** Where a foot ends up after a step, given where it was. */
  def target(step: Step, current: Vec2): Vec2 =
    val lat = step.foot.lateralSign * HalfStance
    step.move match
      case Move.Forward             => Vec2(lat, StepLength)
      case Move.Back                => Vec2(lat, -StepLength)
      case Move.Side                => Vec2(lat + step.foot.lateralSign * StepLength, 0)
      case Move.Cells(n)            => Vec2(lat, current.z + n * CellSize) // relative to the previous position
      case Move.SideCells(n)        => Vec2(lat + step.foot.lateralSign * n * CellSize, 0) // from home, sideways
      case Move.Replace | Move.Rock => current
      case Move.Home | Move.BothHome => home(step.foot)
      case Move.Close | Move.InPlace => home(step.foot)

  private final case class FeetState(left: Vec2, right: Vec2, weight: Foot):
    def apply(step: Step): FeetState =
      val moved = step.foot match
        case Foot.Left  => copy(left = target(step, left), weight = Foot.Left)
        case Foot.Right => copy(right = target(step, right), weight = Foot.Right)
      if step.move != Move.BothHome then moved
      else moved.copy(left = home(Foot.Left), right = home(Foot.Right)) // both feet return home

  private def start(weight: Foot) = FeetState(home(Foot.Left), home(Foot.Right), weight)

  /** The feet before count 1: the closed stance, with the stance steps applied (the weight does not change). */
  private def start(weight: Foot, stance: Vector[Step]): FeetState =
    stance.foldLeft(start(weight)) { (s, step) =>
      step.foot match
        case Foot.Left  => s.copy(left = target(step, s.left))
        case Foot.Right => s.copy(right = target(step, s.right))
    }

  /** Validates the figure and compiles it for the given timing. */
  def compile(figure: Figure, timing: Timing = Timing.On1): Either[List[ValidationError], Timeline] =
    Validation.validate(figure) match
      case Nil    => Right(build(figure, timing))
      case errors => Left(errors)

  def compileOrThrow(figure: Figure, timing: Timing = Timing.On1): Timeline =
    compile(figure, timing).fold(errs => throw IllegalArgumentException(errs.map(_.message).mkString("\n")), identity)

  private def build(figure: Figure, timing: Timing): Timeline =
    val rule          = figure.segments.headOption.map(_.position.followerRule).getOrElse(FollowerRule.Mirror)
    val leaderStart   = start(Validation.LeaderStartWeight, figure.stance)
    val followerStart = start(Validation.LeaderStartWeight.other, figure.stance.map(rule.apply))
    // the follower's own track (Segment.followerFrom) when a segment has one, else she answers the leader's slot
    val raw = figure.slots.zip(figure.followerSlots)
      .scanLeft((leaderStart, followerStart, Option.empty[(Segment, Option[Step], Option[Step])])) {
        case ((l, f, _), ((seg, ls), fSlot)) =>
          val lStep = ls match
            case s: Step => Some(s)
            case Pause   => None
          val fStep = fSlot match
            case s: Step => Some(seg.position.followerRule(s))
            case Pause   => None
          (lStep.fold(l)(l.apply), fStep.fold(f)(f.apply), Some((seg, lStep, fStep)))
      }
      .collect { case (l, f, Some((seg, ls, fs))) => (seg, l, ls, f, fs) }
      .zipWithIndex
      .map { case ((seg, l, ls, f, fs), i) => (seg, l, ls, f, fs, figure.contactAt(Dancer.Leader, i), figure.contactAt(Dancer.Follower, i)) }
    val off     = timing.offset % raw.size
    val shifted = if off == 0 then raw else raw.takeRight(off) ++ raw.dropRight(off)
    val frames = shifted.zipWithIndex.map { case ((seg, l, ls, f, fs, lc, fc), i) =>
      Frame(
        beat = i,
        count = i % 8 + 1,
        position = seg.position,
        holds = seg.holds,
        leader = DancerFrame(
          seg.position.placement(Dancer.Leader),
          l.left + seg.position.footOffset(Dancer.Leader),
          l.right + seg.position.footOffset(Dancer.Leader),
          l.weight, ls, if ls.isDefined then lc else FootContact.Whole),
        follower = DancerFrame(
          seg.position.placement(Dancer.Follower),
          f.left + seg.position.footOffset(Dancer.Follower),
          f.right + seg.position.footOffset(Dancer.Follower),
          f.weight, fs, if fs.isDefined then fc else FootContact.Whole)
      )
    }
    Timeline(figure.name, timing, frames)
