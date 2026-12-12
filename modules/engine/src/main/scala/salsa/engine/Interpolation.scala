package salsa.engine

object Interpolation:
  def clamp01(t: Double): Double = math.max(0.0, math.min(1.0, t))

  /** Ease in/out; 0 at 0, 1 at 1, zero slope at both ends. */
  def smoothstep(t: Double): Double =
    val c = clamp01(t)
    c * c * (3 - 2 * c)

  def lerp(a: Double, b: Double, t: Double): Double = a + (b - a) * t

  /** Interpolates angles along the shorter arc. */
  def lerpAngle(a: Double, b: Double, t: Double): Double =
    val tau = 2 * math.Pi
    val d   = ((b - a + math.Pi) % tau + tau) % tau - math.Pi
    a + d * t
