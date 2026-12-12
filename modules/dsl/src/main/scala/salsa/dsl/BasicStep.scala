package salsa.dsl

/** The basic step (BasicStep), as one table. All distances are grid cells (Timeline.CellSize, 0.24 m), along
  * each dancer's own facing, written for the leader. Every value is the step distance from that foot's PREVIOUS
  * position (cumulative), not an offset from home. The follower is derived by the position's rule: mirrored when the
  * dancers face each other (opposite foot, opposite direction), parallel in Cuddle and the other same-way positions
  * (opposite foot, same direction).
  *
  * REST STANCE (Stance): the figure starts and ends with the leader's L half a cell (half a foot length, 0.12 m)
  * BACK of home, R at home; the follower's R is half a cell forward (face to face; Cuddle: by the position rule).
  * Dancing from the closed stance (feet level), the very first step is therefore a half step (12 cm): the lead-in
  * from the static pose to the first landed count, and the closing step back to closed is a half step again.
  *
  *  | count | leader (step)         | L after | R after | note                                           |
  *  |-------|-----------------------|---------|---------|------------------------------------------------|
  *  | stance| -                     | -0.5    | 0       | rest stance (L half a cell back of home)       |
  *  | 1     | L forward (+1)        | +0.5    | 0       | lands half a cell ahead of home (halfForward)  |
  *  | 2     | R rock                | +0.5    | 0       | weight onto R, no foot moves                   |
  *  | 3     | L backward (-1)       | -0.5    | 0       | back in the rest stance                        |
  *  | 4     | pause                 | -0.5    | 0       | everything holds                               |
  *  | 5     | R backward (-1)       | -0.5    | -1      | R one cell behind home                         |
  *  | 6     | L rock                | -0.5    | -1      | weight onto L, no foot moves                   |
  *  | 7     | R forward (+1)        | -0.5    | 0       | R back home: the rest stance again             |
  *  | 8     | pause                 | -0.5    | 0       | everything holds: the loop closes here         |
  *
  * Count 1 and count 7 use a full cell (forward): from the rest stance L +1 lands at +0.5, and R -1 then +1 returns to
  * home, so after count 8 the feet are exactly in the rest stance and the 8-count repeats with full steps (no half
  * step). Change the table to change the step.
  */
object BasicStep:
  val halfForward: Double = 0.5
  val forward: Double = 1.0
  val backward: Double = -1.0
  val halfBackward: Double = -0.5

  /** The rest stance, written for the leader: the left foot half a cell back of home. */
  val Stance: Vector[Step] = Vector(LF.cells(halfBackward))

  /** The leader's slot on each count 1 to 8. */
  val Counts: Vector[Slot] = Vector(
    LF.cells(forward), // 1: L one cell forward, from the rest stance (-0.5) to +0.5
    RF.rock,               // 2: weight R, no foot moves
    LF.cells(backward), // 3: L one cell back, to the rest stance (-0.5)
    pause,                 // 4: hold
    RF.cells(backward), // 5: R one cell back (-1)
    LF.rock,               // 6: weight L, no foot moves
    RF.cells(forward),           // 7: R one cell forward, back home
    pause                  // 8: hold
  )

  def figure(position: Position): Figure = salsa.dsl.figure("BasicStep", position)(Counts*).withStance(Stance*)
