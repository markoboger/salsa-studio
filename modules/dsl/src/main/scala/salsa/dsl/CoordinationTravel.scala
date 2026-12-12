package salsa.dsl

/** Which way the Koordination travels (the "Richtung" dropdown): in place (today's Koordination), forward ("Adelante") or
  * backward ("Atrás"). Only the Koordination figure reacts to it (see Koordination.withTravel).
  */
enum CoordinationTravel:
  case InPlace, Forward, Backward

  /** +1 forward, -1 backward, 0 in place: the direction of the leader's first third-step on count 1. */
  def sign: Double = this match
    case InPlace  => 0.0
    case Forward  => 1.0
    case Backward => -1.0
