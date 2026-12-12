package salsa.dsl

enum ValidationError:
  case EmptyFigure(figure: String)
  case IncompleteEightCount(figure: String, counts: Int)
  case WeightAlreadyOnFoot(figure: String, index: Int, step: Step)
  case MissingHold(figure: String, index: Int, position: Position, required: HandHold)
  case HandUsedTwice(figure: String, index: Int, hand: HandRef)
  case SelfContact(figure: String, index: Int, contact: Contact)
  /** Two holds cross but no over/under order is given. */
  case CrossingWithoutOrder(figure: String, index: Int, first: HandHold, second: HandHold)
  /** A crossed hold says one arm is on top, the explicit order says the other. */
  case ConflictingCrossingOrder(figure: String, index: Int, hold: HandHold, order: ArmOrder)
  /** The follower track of a segment (Segment.followerFrom) does not have one slot per count. */
  case FollowerTrackLength(figure: String, index: Int, expected: Int, actual: Int)
  /** The follower track steps with the foot her weight is already on (checked like the leader's, in the same start weight). */
  case FollowerWeightAlreadyOnFoot(figure: String, index: Int, step: Step)

  /** 1-based position in the figure, rendered as bar and count. */
  private def where(index: Int): String = s"bar ${index / 8 + 1}, count ${index % 8 + 1}"

  def message: String = this match
    case EmptyFigure(f) => s"Figure '${f}' has no counts."
    case IncompleteEightCount(f, n) =>
      s"Figure '${f}' spans ${n} counts; a figure must fill whole 8-counts (add ${8 - n % 8} counts or pauses)."
    case WeightAlreadyOnFoot(f, i, s) =>
      s"Figure '${f}', ${where(i)}: the leader steps ${s} but the weight is already on the ${s.foot} foot. " +
        "Alternate the feet or use the other foot."
    case MissingHold(f, i, p, h) => s"Figure '${f}', ${where(i)}: position ${p} requires the hold ${h}."
    case HandUsedTwice(f, i, h) =>
      s"Figure '${f}', ${where(i)}: the hand ${h} is used by more than one hold; a hand can only hold one thing."
    case SelfContact(f, i, c) =>
      s"Figure '${f}', ${where(i)}: the contact ${c} touches the dancer's own body; a hand must hold the partner."
    case CrossingWithoutOrder(f, i, a, b) =>
      s"Figure '${f}', ${where(i)}: the holds ${a} and ${b} cross but have no over/under order " +
        "(add ArmOrder.RightOver or ArmOrder.LeftOver)."
    case ConflictingCrossingOrder(f, i, h, o) =>
      s"Figure '${f}', ${where(i)}: the hold ${h} puts the leader's ${h.top.fold("")(_.tag)} arm on top but the order says ${o}."
    case FollowerTrackLength(f, i, expected, actual) =>
      s"Figure '${f}', ${where(i)}: the follower track has ${actual} counts but the segment has ${expected}."
    case FollowerWeightAlreadyOnFoot(f, i, s) =>
      s"Figure '${f}', ${where(i)}: the follower track steps ${s} (leader-written) but the weight is already on that foot. " +
        "Alternate the feet or use the other foot."

object Validation:
  /** The leader starts with the weight on the right foot, ready to step with the left. */
  val LeaderStartWeight: Foot = Foot.Right

  /** Checks the holds of one segment: required holds, hands used twice, self contacts and crossing order. */
  def segmentErrors(name: String, index: Int, seg: Segment): List[ValidationError] =
    import ValidationError.*
    val h = seg.holds
    val missing = seg.position.requiredHolds.toList.sortBy(_.ordinal)
      .filterNot(r => h.handholds.exists(_.covers(r)))
      .map(r => MissingHold(name, index, seg.position, r))
    val twice = h.hands.groupBy(identity).collect { case (r, l) if l.size > 1 => r }.toList
      .sortBy(_.toString).map(r => HandUsedTwice(name, index, r))
    val self = h.contacts.toList.sortBy(_.toString).filter(_.isSelfContact).map(c => SelfContact(name, index, c))
    val ordered = h.topHand.isDefined
    val unordered =
      if ordered then Nil
      else h.crossings(seg.position.followerRule).map((a, b) => CrossingWithoutOrder(name, index, a, b))
    val conflicts = for
      hold <- h.handholds.toList.sortBy(_.ordinal)
      top  <- hold.top.toList
      o    <- h.order.toList
      if o.top != top
    yield ConflictingCrossingOrder(name, index, hold, o)
    missing ++ twice ++ self ++ unordered ++ conflicts

  def validate(figure: Figure): List[ValidationError] =
    import ValidationError.*
    if figure.counts == 0 then List(EmptyFigure(figure.name))
    else
      val length =
        if figure.counts % 8 != 0 then List(IncompleteEightCount(figure.name, figure.counts)) else Nil
      val holds = figure.slots.zipWithIndex.collect {
        case ((seg, _), i) if (i == 0 || figure.slots(i - 1)._1 != seg) => segmentErrors(figure.name, i, seg)
      }.flatten.toList
      val (_, weight) = figure.slots.zipWithIndex.foldLeft((LeaderStartWeight, List.empty[ValidationError])) {
        case ((w, errs), ((_, s: Step), i)) =>
          if s.foot == w then (w, WeightAlreadyOnFoot(figure.name, i, s) :: errs) else (s.foot, errs)
        case (acc, _) => acc
      }
      // the optional follower track (Segment.followerFrom): one slot per count, alternating feet like the leader's
      val trackLength = figure.segments.foldLeft((0, List.empty[ValidationError])) { case ((start, errs), seg) =>
        (start + seg.counts, seg.followerFrom.filter(_.size != seg.counts).fold(errs)(t => errs :+ FollowerTrackLength(figure.name, start, seg.counts, t.size)))
      }._2
      val followerWeight =
        if trackLength.nonEmpty || !figure.segments.exists(_.followerFrom.isDefined) then Nil
        else
          figure.followerSlots.zipWithIndex.foldLeft((LeaderStartWeight, List.empty[ValidationError])) {
            case ((w, errs), (s: Step, i)) =>
              if s.foot == w then (w, FollowerWeightAlreadyOnFoot(figure.name, i, s) :: errs) else (s.foot, errs)
            case (acc, _) => acc
          }._2.reverse
      length ++ holds ++ weight.reverse ++ trackLength ++ followerWeight
