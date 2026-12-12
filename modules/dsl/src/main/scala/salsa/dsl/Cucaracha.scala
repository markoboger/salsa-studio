package salsa.dsl

/** Cucaracha (FIRST DRAFT, Marko will confirm or correct), written for the leader like BasicStep; the follower is
  * derived by the position's rule (closed: mirrored, the opposite foot, so she steps to HER right on 1 when he steps to his
  * left: both travel to the same side of the room).
  *
  * The leader steps one grid cell (0.24 m) to the side, shifts the weight back in place, brings the foot home, pauses;
  * then the same to the other side. All steps are sideways; nothing travels forward or backward.
  *
  *  | count | leader              | weight | note                                           |
  *  |-------|---------------------|--------|------------------------------------------------|
  *  | 1     | L side, 1 cell      | L      | L one cell (0.24 m) to his left of home        |
  *  | 2     | R rock              | R      | weight back onto R, no foot moves ("back")     |
  *  | 3     | L home              | L      | L closes to its home spot ("back")             |
  *  | 4     | pause               | L      | everything holds                               |
  *  | 5     | R side, 1 cell      | R      | R one cell to his right of home                |
  *  | 6     | L rock              | L      | weight back onto L, no foot moves ("back")     |
  *  | 7     | R home              | R      | R closes to its home spot ("back")             |
  *  | 8     | pause               | R      | everything holds: the loop closes here         |
  *
  * Both feet are together before count 1 (no rest stance) and after count 8; the weight is on R in both places, so the
  * loop is seamless. Marko's pattern "left, back, back, right, back, back" is read as counts 1 2 3 / 5 6 7, with the
  * pauses on 4 and 8.
  */
object Cucaracha:
  /** The display name of the figure (as in the figure list). */
  val Name: String = "Cucaracha"

  /** The side step: one grid cell (Timeline.CellSize), measured from the foot's home spot. */
  val SideCells: Double = 1.0

  /** The leader's slot on each count 1 to 8. */
  val Counts: Vector[Slot] = Vector(
    LF.sideCells(SideCells), // 1: L one cell to the left, weight L
    RF.rock,                 // 2: weight back onto R, no foot moves
    LF.home,                 // 3: L back home, weight L
    pause,                   // 4: hold
    RF.sideCells(SideCells), // 5: R one cell to the right, weight R
    LF.rock,                 // 6: weight back onto L, no foot moves
    RF.home,                 // 7: R back home, weight R
    pause                    // 8: hold, the loop closes
  )

  /** Is this figure (by its timeline name) a Cucaracha? */
  def isCucaracha(figureName: String): Boolean = figureName == Name

  def figure(position: Position): Figure = salsa.dsl.figure(Name, position)(Counts*)
