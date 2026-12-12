package salsa.dsl

/** A run of counts danced in one position with one set of hand holds. */
final case class Segment(position: Position, holds: Set[HandHold], slots: Vector[Slot]):
  def counts: Int = slots.size

/** A salsa figure: an immutable value that composes with andThen and repeat. */
final case class Figure(name: String, segments: Vector[Segment]):
  def counts: Int = segments.map(_.counts).sum

  /** Dance this figure, then next. */
  infix def andThen(next: Figure): Figure = Figure(s"${name}, ${next.name}", segments ++ next.segments)

  /** Dance this figure times times in a row. */
  def repeat(times: Int): Figure =
    require(times >= 1, s"repeat needs at least 1 repetition, got ${times}")
    if times == 1 then this
    else Figure(s"${name} x${times}", Vector.fill(times)(segments).flatten)

  def named(newName: String): Figure = copy(name = newName)

  /** Moves the whole figure into another position (with that position's default holds unless given). */
  def in(position: Position, holds: HandHold*): Figure =
    val hs = if holds.isEmpty then position.defaultHolds else holds.toSet
    copy(segments = segments.map(_.copy(position = position, holds = hs)))

  /** Replaces the hand holds of every segment. */
  def holding(holds: HandHold*): Figure = copy(segments = segments.map(_.copy(holds = holds.toSet)))

  /** All counts in order, each with the segment it belongs to. */
  def slots: Vector[(Segment, Slot)] = segments.flatMap(s => s.slots.map(s -> _))
