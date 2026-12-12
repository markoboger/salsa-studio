package salsa.engine

import salsa.dsl.Dancer

/** Which mannequins are shown in the 3D view. Only visibility changes, never the pose. */
enum DancerVisibility:
  case Both, LeaderOnly, FollowerOnly

  def shows(d: Dancer): Boolean = (this, d) match
    case (Both, _)                           => true
    case (LeaderOnly, Dancer.Leader)         => true
    case (FollowerOnly, Dancer.Follower)     => true
    case _                                   => false

  /** Short label for the segmented toggle buttons in the UI. */
  def label: String = this match
    case Both         => "Both"
    case LeaderOnly   => "Leader"
    case FollowerOnly => "Follower"

object DancerVisibility:
  val Default: DancerVisibility = Both

  def parse(s: String): Option[DancerVisibility] = values.find(_.toString == s)
