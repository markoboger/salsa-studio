package salsa.engine

import salsa.dsl.*

/** How the view follows a travelling dance (Koordination Adelante / Atras). Pure.
  *
  * The camera moves along with the couple (TimelinePlayer.travelAt, smooth over the bar): its position and its target
  * move by the same delta every frame, so the user's own orbit / zoom stays as it is and the couple stays in view. The
  * parquet floor follows in whole checkerboard periods (two cells), so it looks endless and never shifts its pattern
  * under the feet; the slot line stays where it is (it marks the slot in the room).
  */
object TravelView:
  /** One period of the parquet checkerboard: two cells (0.48 m). */
  val FloorPeriod: Double = 2 * Timeline.CellSize

  /** Where the floor mesh goes for a travel offset: the offset rounded to whole checkerboard periods. */
  def floorOffset(travel: Vec2): Vec2 =
    Vec2(math.round(travel.x / FloorPeriod) * FloorPeriod, math.round(travel.z / FloorPeriod) * FloorPeriod)

  /** How far the camera (position and target) moves when the travel goes from shown to now. */
  def cameraDelta(shown: Vec2, now: Vec2): Vec2 = now - shown
