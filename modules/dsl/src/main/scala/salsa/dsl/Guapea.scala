package salsa.dsl

/** Guapea: a BasicStep variant where only the LEADER changes; the follower dances her normal BasicStep unchanged (Marko, 2026-12-12).
  * The leader's steps are written here; the follower's footwork is the BasicStep's, derived by the position's rule from
  * BasicStep.Counts (Figure.followerDances), so it is identical to the BasicStep's follower in every position.
  *
  * Units as in BasicStep: grid cells (Timeline.CellSize, 0.24 m) along each dancer's own facing, written for the leader;
  * the rest stance is the BasicStep's (L half a cell back of home), so the lead-in from the closed stance (beat -1) is the
  * same half step.
  *
  *  | count | leader                 | L after | R after | weight | note                                                  |
  *  |-------|------------------------|---------|---------|--------|-------------------------------------------------------|
  *  | stance| -                      | -0.5    | 0       | R      | rest stance (as BasicStep)                            |
  *  | 1     | L BACKWARD (-1)        | -1.5    | 0       | L      | the BasicStep's forward step, reversed                |
  *  | 2     | R rock                 | -1.5    | 0       | R      | weight onto R, no foot moves                          |
  *  | 3     | L forward (+1)         | -0.5    | 0       | L      | closes: back in the rest stance                       |
  *  | 4     | pause                  | -0.5    | 0       | L      | everything holds                                      |
  *  | 5     | R SIDEWAYS (SideStep)  | -0.5    | 0, out  | R      | a small step to his right, making room for her L      |
  *  | 6     | L rock                 | -0.5    | out     | L      | weight back onto L, no foot moves                     |
  *  | 7     | R home                 | -0.5    | 0       | R      | R returns to its starting spot: the loop closes       |
  *  | 8     | pause                  | -0.5    | 0       | R      | everything holds                                      |
  *
  * The follower (BasicStep, mirrored face to face): R back on 1 (so, with his L back, the couple moves APART on 1 and
  * the hold stretches), L rock on 2, R forward on 3, pause, L forward on 5 (her foot lands between his legs, in the gap his
  * sideways step opens), R rock, L back on 7, pause.
  *
  * The side step on 5: the follower's L lands at z = +0.21 m (closed position: her feet sit 0.10 m to her left), the
  * leader's R stands at z = +0.11 m. Shoes are 0.24 m long and 0.09 m wide, so her L has to land with his R at least
  * 0.19 m out for the two shoes not to overlap; the step is SideStepMetres = 0.20 m (1 cm between the shoes), see GuapeaGeometrySpec.
  * A 0.10 to 0.12 m step would leave his R under her L.
  */
object Guapea:
  /** The display name of the figure (as in the figure list); Guapea is a dance term, so it stays as it is. */
  val Name: String = "Guapea"

  /** The leader's sideways step on count 5, in metres: the smallest round size that lets her L land clear of his R. */
  val SideStepMetres: Double = 0.20

  /** The same step in grid cells (Timeline.CellSize), as Move.SideCells measures it, from the foot's home spot. */
  val SideStepCells: Double = SideStepMetres / Timeline.CellSize

  /** The leader's slot on each count 1 to 8. */
  val Counts: Vector[Slot] = Vector(
    LF.cells(BasicStep.backward),    // 1: L one cell BACK, from the rest stance (-0.5) to -1.5 (BasicStep: forward)
    RF.rock,                         // 2: weight onto R, no foot moves
    LF.cells(BasicStep.forward),     // 3: L one cell forward, back to the rest stance (-0.5)
    pause,                           // 4: hold
    RF.sideCells(SideStepCells),     // 5: R a small step to the side (BasicStep: one cell back), weight R
    LF.rock,                         // 6: weight back onto L, no foot moves
    RF.home,                         // 7: R back to its starting spot (BasicStep: one cell forward)
    pause                            // 8: hold, the loop closes
  )

  /** The follower's footwork: her normal BasicStep (leader-written slots, derived by the position's rule). */
  val FollowerFrom: Vector[Slot] = BasicStep.Counts

  def figure(position: Position): Figure =
    salsa.dsl.figure(Name, position)(Counts*).withStance(BasicStep.Stance*).followerDances(FollowerFrom*)
