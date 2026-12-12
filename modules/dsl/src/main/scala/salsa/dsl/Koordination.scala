package salsa.dsl

/** Koordination: the coordination exercise of the basic step, danced IN PLACE. Only the weight moves; no foot ever leaves
  * its spot, nothing travels forward or backward. The hip swing is not written here: the engine (HipMotion) derives it
  * from the weight, so every weight transfer swings the hips over the weighted foot: sideways shift and rotation.
  *
  * Written for the leader, like BasicStep; the follower is derived by the position's rule (mirrored face to face: the
  * opposite foot, so she shifts onto L while he shifts onto R).
  *
  *  | count | leader  | weight | note                                        |
  *  |-------|---------|--------|---------------------------------------------|
  *  | 1     | L rock  | L      | weight onto L, no foot moves                |
  *  | 2     | R rock  | R      | weight onto R                               |
  *  | 3     | L rock  | L      | weight onto L                               |
  *  | 4     | pause   | L      | everything holds                            |
  *  | 5     | R rock  | R      | the pattern mirrored: R first               |
  *  | 6     | L rock  | L      | weight onto L                               |
  *  | 7     | R rock  | R      | weight onto R                               |
  *  | 8     | pause   | R      | everything holds: the loop closes here      |
  *
  * There is no rest stance: both feet stay on their home spots (feet together), so the figure starts and ends exactly
  * where it began. The weight is on R after count 8 and on R before count 1 (Validation.LeaderStartWeight), so the
  * loop is seamless: the weight moves from R to L on the way into count 1, the same swing as on any other count.
  *
  * HEELS (Marko, 18:52): on the shifting counts 1, 2, 3 and 5, 6, 7 the UNWEIGHTED foot lifts its heel (the raised-foot
  * state, FootModel Raised: heel up, ball on the floor, the knee bends), the weighted foot stays flat; on the pauses 4 and
  * 8 both feet are flat. The heel rises and lowers smoothly within each count (engine KoordinationHeels).
  */
object Koordination:
  /** The display name of the figure (as in the figure list). */
  val Name: String = "Koordination"

  /** The leader's slot on each count 1 to 8. */
  val Counts: Vector[Slot] = Vector(
    LF.rock, // 1: weight L, no foot moves
    RF.rock, // 2: weight R
    LF.rock, // 3: weight L
    pause,   // 4: hold
    RF.rock, // 5: weight R (mirrored: the other foot first)
    LF.rock, // 6: weight L
    RF.rock, // 7: weight R
    pause    // 8: hold, the loop closes
  )

  def figure(position: Position): Figure = salsa.dsl.figure(Name, position)(Counts*)

  /** The length of the third-step of Adelante / Atras in grid cells: one third of the basic step's forward step (one cell). */
  val TravelCells: Double = BasicStep.forward / 3.0

  /** The length of the third-step in metres (0.24 m / 3 = 0.08 m). */
  val TravelMetres: Double = TravelCells * Timeline.CellSize

  /** The leader's slot on each count 1 to 8 when the Koordination travels (KS-67, Marko 20:57). In place it is Counts.
    * Adelante: EVERY step goes one third-step (1/3 cell = 0.08 m) forward, nothing returns home, so the couple travels
    * across the floor; Atras is the same backward. The weight is on the same foot on every count as in Counts:
    *
    *  | count | leader Adelante (Atras: backward) | weight | L after | R after |
    *  |-------|-----------------------------------|--------|---------|---------|
    *  | 1     | L one third forward               | L      | +1/3    | 0       |
    *  | 2     | R one third forward               | R      | +1/3    | +1/3    |
    *  | 3     | L one third forward               | L      | +2/3    | +1/3    |
    *  | 4     | pause                             | L      | +2/3    | +1/3    |
    *  | 5     | R one third forward               | R      | +2/3    | +2/3    |
    *  | 6     | L one third forward               | L      | +1      | +2/3    |
    *  | 7     | R one third forward               | R      | +1      | +1      |
    *  | 8     | pause: feet together again        | R      | +1      | +1      |
    *
    * Per 8-count every foot moves 3 x 0.08 m = 0.24 m (one cell, the length of a basic-step step), the feet are together
    * again after count 8, one cell further on. The timeline holds one 8-count; the engine (TimelinePlayer.loopShift) adds
    * the cell per bar, so the travel keeps accumulating over the bars. The follower answers by the position's rule
    * (mirrored: the opposite foot, backward when he goes forward), so the two stay face to face at the same distance.
    */
  def counts(travel: CoordinationTravel): Vector[Slot] =
    if travel == CoordinationTravel.InPlace then Counts
    else
      val t = travel.sign * TravelCells
      Vector(LF.cells(t), RF.cells(t), LF.cells(t), pause, RF.cells(t), LF.cells(t), RF.cells(t), pause)

  /** How far the leader travels per 8-count, in cells (+1 Adelante, -1 Atras, 0 in place): six third-steps, three per foot. */
  def cellsPerBar(travel: CoordinationTravel): Double = travel.sign * 3 * TravelCells

  /** The Koordination in a position, in place, forward (Adelante) or backward (Atras). It keeps the name Koordination, so
    * the heels and the hip tilt of the Koordination apply to every direction.
    */
  def figure(position: Position, travel: CoordinationTravel): Figure =
    salsa.dsl.figure(Name, position)(counts(travel)*)

  /** The figure as danced with the chosen direction: a Koordination travels, every other figure is returned unchanged. */
  def withTravel(f: Figure, travel: CoordinationTravel): Figure =
    if travel == CoordinationTravel.InPlace || !isKoordination(f.name) || f.segments.size != 1 then f
    else f.copy(segments = Vector(f.segments.head.copy(slots = counts(travel))))

  /** Is this figure (by its timeline name) a Koordination? */
  def isKoordination(figureName: String): Boolean = figureName == Name

  /** Does this count lift a heel at all? Only the shifting counts (a step in place); the pauses 4 and 8 keep both feet flat. */
  def liftsHeel(slot: Slot): Boolean = slot != Pause

  /** Is this foot's heel up on a count: the count shifts the weight and the foot does not carry it (it is unweighted). */
  def heelUp(slot: Slot, weight: Foot, foot: Foot): Boolean = liftsHeel(slot) && foot != weight
