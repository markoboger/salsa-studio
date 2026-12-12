package salsa.dsl

enum ValidationError:
  case EmptyFigure(figure: String)
  case IncompleteEightCount(figure: String, counts: Int)
  case WeightAlreadyOnFoot(figure: String, index: Int, step: Step)
  case MissingHold(figure: String, index: Int, position: Position, required: HandHold)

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

object Validation:
  /** The leader starts with the weight on the right foot, ready to step with the left. */
  val LeaderStartWeight: Foot = Foot.Right

  def validate(figure: Figure): List[ValidationError] =
    import ValidationError.*
    if figure.counts == 0 then List(EmptyFigure(figure.name))
    else
      val length =
        if figure.counts % 8 != 0 then List(IncompleteEightCount(figure.name, figure.counts)) else Nil
      val holds = figure.slots.zipWithIndex.collect {
        case ((seg, _), i) if (i == 0 || figure.slots(i - 1)._1 != seg) =>
          seg.position.requiredHolds.diff(seg.holds).toList.map(h => MissingHold(figure.name, i, seg.position, h))
      }.flatten.toList
      val (_, weight) = figure.slots.zipWithIndex.foldLeft((LeaderStartWeight, List.empty[ValidationError])) {
        case ((w, errs), ((_, s: Step), i)) =>
          if s.foot == w then (w, WeightAlreadyOnFoot(figure.name, i, s) :: errs) else (s.foot, errs)
        case (acc, _) => acc
      }
      length ++ holds ++ weight.reverse
