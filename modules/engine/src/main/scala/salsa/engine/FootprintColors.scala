package salsa.engine

import salsa.dsl.{Dancer, Foot}

/** The colours of the shoeprints (0xRRGGBB; drawn by salsa.web.FootprintView), per dancer and foot. Blue stays the
  * leader's base and red the follower's; left and right differ so the feet can be told apart at a glance, also faded:
  *  - Leader left: a deeper blue leaning slightly green (teal-ish); Leader right: the original blue.
  *  - Follower left: a strong, redder red; Follower right: a lilac / purple red.
  */
object FootprintColors:
  val LeaderLeft: Int    = 0x0f7f9a
  val LeaderRight: Int   = 0x3b7be0
  val FollowerLeft: Int  = 0xe01f2c
  val FollowerRight: Int = 0xb5489c

  def of(d: Dancer, f: Foot): Int = (d, f) match
    case (Dancer.Leader, Foot.Left)    => LeaderLeft
    case (Dancer.Leader, Foot.Right)   => LeaderRight
    case (Dancer.Follower, Foot.Left)  => FollowerLeft
    case (Dancer.Follower, Foot.Right) => FollowerRight

  def rgb(c: Int): (Int, Int, Int) = ((c >> 16) & 255, (c >> 8) & 255, c & 255)

  /** The hue in degrees [0, 360). */
  def hue(c: Int): Double =
    val (r, g, b) = rgb(c)
    val (rf, gf, bf) = (r / 255.0, g / 255.0, b / 255.0)
    val mx = math.max(rf, math.max(gf, bf)); val mn = math.min(rf, math.min(gf, bf)); val d = mx - mn
    if d < 1e-9 then 0.0
    else
      val h = if mx == rf then 60 * (((gf - bf) / d) % 6) else if mx == gf then 60 * ((bf - rf) / d + 2) else 60 * ((rf - gf) / d + 4)
      (h + 360) % 360

  /** The colour seen when drawn with an opacity over a background (alpha blending). */
  def blend(c: Int, over: Int, opacity: Double): Int =
    val (r, g, b) = rgb(c); val (r0, g0, b0) = rgb(over)
    def mix(a: Int, z: Int) = math.round(z + (a - z) * opacity).toInt
    (mix(r, r0) << 16) | (mix(g, g0) << 8) | mix(b, b0)

  /** Euclidean distance of two colours in RGB (0..441). */
  def distance(a: Int, b: Int): Double =
    val (r1, g1, b1) = rgb(a); val (r2, g2, b2) = rgb(b)
    math.sqrt(math.pow(r1 - r2, 2) + math.pow(g1 - g2, 2) + math.pow(b1 - b2, 2))

  /** A typical parquet tone the prints are seen on (for the faded-contrast check). */
  val Parquet: Int = 0xb98a5a
