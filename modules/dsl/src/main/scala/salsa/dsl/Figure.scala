package salsa.dsl

/** A run of counts danced in one position with one set of hand holds.
  *
  * slots: the leader's footwork, one slot per count. followerFrom (optional): leader-written slots, one per count, from
  * which the FOLLOWER's footwork is derived by the position's follower rule INSTEAD of from slots, so the follower can
  * step independently of the leader (None, the default: she answers the leader's slots, as always).
  */
final case class Segment(position: Position, holds: Holds, slots: Vector[Slot], followerFrom: Option[Vector[Slot]] = None):
  def counts: Int = slots.size

  /** The leader-written slots the follower's footwork is derived from on each count. */
  def followerSlots: Vector[Slot] = followerFrom.getOrElse(slots)

/** A salsa figure: an immutable value that composes with andThen and repeat.
  *
  * stance: the figure's rest stance, as leader steps (relative cells from home, usually Move.Cells) that put feet
  * away from the closed stance before count 1 without changing the weight. The follower's feet are derived by the
  * first position's follower rule. Empty: the feet start together (closed stance). The figure is cyclic and ends in
  * this stance, so it closes cleanly when its counts bring each foot back to where it started.
  */
final case class Figure(name: String, segments: Vector[Segment], stance: Vector[Step] = Vector.empty):
  def counts: Int = segments.map(_.counts).sum

  /** Dance this figure, then next. */
  infix def andThen(next: Figure): Figure = copy(name = s"${name}, ${next.name}", segments = segments ++ next.segments)

  /** This figure with the given rest stance (see stance). */
  def withStance(steps: Step*): Figure = copy(stance = steps.toVector)

  /** The follower dances the footwork the position's rule derives from these leader-written slots (one per count) instead
    * of answering the leader's slots, so she can step independently of him. Only for a figure of one segment.
    * {{{
    * figure("Guapea", Closed)(LF.cells(-1), ...).followerDances(BasicStep.Counts*)   // she keeps her BasicStep
    * }}}
    */
  def followerDances(slots: Slot*): Figure =
    require(segments.size == 1, s"followerDances needs a figure of exactly one segment, '${name}' has ${segments.size}")
    copy(segments = Vector(segments.head.copy(followerFrom = Some(slots.toVector))))

  /** All counts' follower slots in order (aligned with slots): the leader's own slots unless a segment has followerFrom. */
  def followerSlots: Vector[Slot] = segments.flatMap(_.followerSlots)

  /** Dance this figure times times in a row. */
  def repeat(times: Int): Figure =
    require(times >= 1, s"repeat needs at least 1 repetition, got ${times}")
    if times == 1 then this
    else copy(name = s"${name} x${times}", segments = Vector.fill(times)(segments).flatten)

  def named(newName: String): Figure = copy(name = newName)

  /** Moves the whole figure into another position (with that position's default holds unless given). */
  def in(position: Position, holds: HoldItem*): Figure =
    val hs = if holds.isEmpty then position.defaults else Holds.of(holds*)
    copy(segments = segments.map(_.copy(position = position, holds = hs)))

  /** This figure danced from a retained starting pose: the segments in the figure's first position are moved to
    * position. Segments with the position's default holds get the new position's defaults with planes (the chosen hand
    * planes, falling back to the position's own default planes); segments with holds the figure defined itself keep
    * them, the chosen planes only filling in the hands that have no plane. Other positions are left as they are.
    */
  def startingFrom(position: Position, planes: HandPlanes = HandPlanes.Auto): Figure =
    val base = segments.headOption.map(_.position)
    def merge(own: HandPlanes, fallback: HandPlanes) =
      HandPlanes(planes.left.orElse(own.left).orElse(fallback.left), planes.right.orElse(own.right).orElse(fallback.right))
    copy(segments = segments.map { seg =>
      if !base.contains(seg.position) then seg
      else if seg.holds == seg.position.defaults then
        seg.copy(position = position, holds = position.defaults.copy(planes = merge(HandPlanes.Auto, position.defaultPlanes)))
      else seg.copy(position = position, holds = seg.holds.copy(planes = merge(seg.holds.planes, HandPlanes.Auto)))
    })

  /** Replaces the holds of every segment. */
  def holding(holds: HoldItem*): Figure = copy(segments = segments.map(_.copy(holds = Holds.of(holds*))))

  /** All counts in order, each with the segment it belongs to. */
  def slots: Vector[(Segment, Slot)] = segments.flatMap(s => s.slots.map(s -> _))
