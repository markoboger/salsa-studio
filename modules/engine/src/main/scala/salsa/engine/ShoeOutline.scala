package salsa.engine

import salsa.dsl.{Dancer, Foot, Vec2}

/** The shoeprint outlines of the footprints (pure geometry; drawn by salsa.web.FootprintView).
  *
  * A shoeprint is what a dance shoe leaves on the floor: the sole (forepart, for the leader also the waist) and, separate
  * from it, the heel. The follower wears a ladies' dance shoe: narrow, with a pointed toe and a small separate heel tip
  * (the shank between ball and heel does not touch the floor). The leader wears a men's dance shoe: broader, with a
  * rounded toe and a separate block heel.
  *
  * Coordinates in metres in the shoe's own frame, centred on the footprint centre: x across (+ = the dancer's left),
  * z along the foot (+ = towards the toe). A LEFT shoe has its outer side (little toe) at +x; the right shoe is its mirror
  * (x negated). Sizes: FootprintShape (length along z, width across x).
  *
  * The parts, used for the contact variants: Sole and Heel together are the whole print (Step); Ball is the ball strip of
  * the sole (Tap); Toe is its front tip (Tipp). Ball and Toe are slices of the same sole outline, so they fit inside it.
  */
object ShoeOutline:
  enum Part:
    case Sole, Heel, Ball, Toe

  /** The sole outline as keys along the shoe (unit coordinates: v along in lengths, -0.5 heel end .. 0.5 toe tip; outer
    * and inner edge u in widths, outer > inner) for a LEFT shoe.
    */
  final case class Key(v: Double, outer: Double, inner: Double)

  /** Ladies' dance shoe: the forepart only, widest at the ball, tapering to a point a little towards the big toe. */
  val FollowerSole: Vector[Key] = Vector(
    Key(-0.08, 0.24, -0.20), Key(0.04, 0.40, -0.38), Key(0.17, 0.47, -0.47), Key(0.29, 0.42, -0.45),
    Key(0.39, 0.27, -0.34), Key(0.46, 0.10, -0.19), Key(0.50, -0.07, -0.07))

  /** Men's dance shoe: forepart and narrow waist, broad at the ball, with a rounded toe. */
  val LeaderSole: Vector[Key] = Vector(
    Key(-0.20, 0.20, -0.12), Key(-0.06, 0.30, -0.22), Key(0.09, 0.45, -0.42), Key(0.22, 0.50, -0.48),
    Key(0.34, 0.47, -0.46), Key(0.43, 0.36, -0.38), Key(0.48, 0.20, -0.25), Key(0.50, 0.02, -0.10))

  def soleKeys(d: Dancer): Vector[Key] = if d == Dancer.Leader then LeaderSole else FollowerSole

  /** The slices (v from, to) of the sole for the Tap (ball) and Tipp (toe tip) prints. */
  def ballRange(d: Dancer): (Double, Double) = if d == Dancer.Leader then (0.02, 0.32) else (0.03, 0.31)
  def toeRange(d: Dancer): (Double, Double)  = if d == Dancer.Leader then (0.36, 0.50) else (0.35, 0.50)

  /** Center of the ball of the foot in the shoe's local frame (metres, relative to footprint center):
    * x across (+ = dancer's left), z along (+ = toward toe). Used as the pivot center during a Pivot.
    */
  def ballCenterLocal(d: Dancer, f: Foot): Vec2 =
    val (v0, v1)       = ballRange(d)
    val v              = (v0 + v1) * 0.5
    val (outer, inner) = edgeAt(soleKeys(d), v)
    val u              = (outer + inner) * 0.5 * (if f == Foot.Left then 1.0 else -1.0)
    val s              = FootprintShape.of(d)
    Vec2(u * s.width, v * s.length)

  /** The follower's heel tip: a small oval (centre v, radii across u and along v, in widths / lengths). */
  val FollowerHeel: (Double, Double, Double) = (-0.425, 0.10, 0.042)

  /** The leader's block heel: a rounded rectangle (u from, to; v from, to; corner radius in widths). */
  /** ... narrower than the shoe, slightly tapered towards the back, with softly rounded corners (a dress-shoe heel). */
  val LeaderHeel: (Double, Double, Double, Double, Double) = (-0.27, 0.28, -0.495, -0.29, 0.11)

  /** Catmull-Rom interpolation of the edges at v (clamped to the keys). */
  def edgeAt(keys: Vector[Key], v: Double): (Double, Double) =
    val n = keys.size
    if v <= keys.head.v then (keys.head.outer, keys.head.inner)
    else if v >= keys.last.v then (keys.last.outer, keys.last.inner)
    else
      val i  = keys.lastIndexWhere(_.v <= v).min(n - 2)
      val k0 = keys(math.max(0, i - 1)); val k1 = keys(i); val k2 = keys(i + 1); val k3 = keys(math.min(n - 1, i + 2))
      val t  = (v - k1.v) / (k2.v - k1.v)
      def cr(p0: Double, p1: Double, p2: Double, p3: Double): Double =
        val t2 = t * t; val t3 = t2 * t
        0.5 * (2 * p1 + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t2 + (-p0 + 3 * p1 - 3 * p2 + p3) * t3)
      def clamp(u: Double) = math.max(-0.5, math.min(0.5, u)) // the spline never pokes out of the footprint's width
      (clamp(cr(k0.outer, k1.outer, k2.outer, k3.outer)), clamp(cr(k0.inner, k1.inner, k2.inner, k3.inner)))

  /** The sole outline between v0 and v1 (unit, LEFT shoe): the outer edge forward, then the inner edge back. */
  private def soleSlice(d: Dancer, v0: Double, v1: Double, samples: Int): Vector[(Double, Double)] =
    val keys = soleKeys(d)
    val a    = math.max(v0, keys.head.v)
    val b    = math.min(v1, keys.last.v)
    val vs   = Vector.tabulate(samples + 1)(i => a + (b - a) * i / samples)
    val outer = vs.map(v => (edgeAt(keys, v)._1, v))
    val inner = vs.reverse.map(v => (edgeAt(keys, v)._2, v))
    // the tip: where both edges meet, one point
    val innerNoTip = if math.abs(outer.last._1 - inner.head._1) < 1e-9 then inner.tail else inner
    outer ++ innerNoTip

  private def heel(d: Dancer, samples: Int): Vector[(Double, Double)] =
    if d == Dancer.Follower then
      val (v, ru, rv) = FollowerHeel
      Vector.tabulate(samples)(i => { val a = 2 * math.Pi * i / samples; (ru * math.cos(a), v + rv * math.sin(a)) })
    else
      val (u0, u1, v0, v1, r) = LeaderHeel
      val s   = FootprintShape.Leader
      val rv  = r * s.width / s.length // the same radius in metres across and along
      val per = math.max(2, samples / 4)
      def arc(cu: Double, cv: Double, from: Double) =
        Vector.tabulate(per + 1)(i => { val a = from + math.Pi / 2 * i / per; (cu + r * math.cos(a), cv + rv * math.sin(a)) })
      arc(u1 - r, v1 - rv, 0) ++ arc(u0 + r, v1 - rv, math.Pi / 2) ++ arc(u0 + r, v0 + rv, math.Pi) ++ arc(u1 - r, v0 + rv, 1.5 * math.Pi)

  /** The outline of a part of the shoeprint in metres (shoe frame, see above), mirrored for the right foot. Counter-
    * clockwise for the left shoe (x across, z along), clockwise for the right one.
    */
  def outline(d: Dancer, foot: Foot, part: Part, samples: Int = 24): Vector[Vec2] =
    val s = FootprintShape.of(d)
    val unit = part match
      case Part.Sole => soleSlice(d, -0.5, 0.5, samples)
      case Part.Heel => heel(d, samples)
      case Part.Ball => val (a, b) = ballRange(d); soleSlice(d, a, b, samples / 2)
      case Part.Toe  => val (a, b) = toeRange(d); soleSlice(d, a, b, samples / 2)
    val side = if foot == Foot.Left then 1.0 else -1.0
    unit.map((u, v) => Vec2(u * s.width * side, v * s.length))

  /** The outline pushed outwards by d metres (each vertex along its outward normal; either winding), for the neon ring
    * of the next step (FootprintView): the ring lies between the outline and its offset.
    */
  def offset(points: Vector[Vec2], d: Double): Vector[Vec2] =
    val n    = points.size
    val sign = if area(points) >= 0 then 1.0 else -1.0 // counter-clockwise: outward is to the right of the direction
    points.indices.toVector.map { i =>
      val prev = points((i - 1 + n) % n); val next = points((i + 1) % n)
      val t    = next - prev
      val len  = t.length
      if len < 1e-12 then points(i)
      else points(i) + Vec2(t.z / len, -t.x / len) * (d * sign)
    }

  /** The signed area (m², shoelace formula) of an outline: positive when counter-clockwise in (x, z). */
  def area(points: Vector[Vec2]): Double =
    points.indices.map { i => val a = points(i); val b = points((i + 1) % points.size); a.x * b.z - b.x * a.z }.sum / 2

  /** The half width (m) of the sole at v (unit along the shoe). */
  def widthAt(d: Dancer, v: Double): Double =
    val (o, i) = edgeAt(soleKeys(d), v)
    (o - i) * FootprintShape.of(d).width

/** How the footprints sit on the floor and in the draw order (salsa.web.FootprintView).
  *
  * They lie just above the parquet (y = 0), below the shoes' soles, and are drawn with the depth test on, so the
  * mannequins' feet and bodies are drawn over them: the dancers visibly stand on their prints. polygonOffset pulls them
  * towards the camera in the depth buffer so they never z-fight with the floor. They write no depth (transparent marks
  * on top of each other). The slot line does not write depth either, so the prints show on it. A hidden dancer's
  * mannequin is not drawn at all, so their prints stay fully visible; picking is on the floor plane (FootprintEditor),
  * never blocked by a body. Only the edit affordances (handle, halo) ignore depth, so they can always be seen and grabbed.
  */
object FootprintLayer:
  /** Height of the prints above the floor (m): just above the parquet, far below the slot line top (0.005). */
  val Height: Double = 0.0015
  /** The filled contact part (Tap, Tipp) above its ghost (m). */
  val Lift: Double = 0.0002
  val DepthTest: Boolean   = true
  val DepthWrite: Boolean  = false
  val PolygonOffsetFactor: Double = -2.0
  val PolygonOffsetUnits: Double  = -4.0
  /** Draw order among the transparent objects (after the opaque floor and mannequins): ghosts, fills, labels, then the
    * edit affordances.
    */
  val OrderGhost: Int  = 10
  val OrderFill: Int   = 11
  val OrderLabel: Int  = 12
  val OrderHalo: Int   = 20
  val OrderHandle: Int = 21
  /** The top of the slot line (BoxGeometry height 0.004 at y 0.003), above which the prints used to float. */
  val SlotTop: Double = 0.005
