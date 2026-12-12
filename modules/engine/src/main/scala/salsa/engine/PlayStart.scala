package salsa.engine

import salsa.dsl.*

/** Dancing a figure from a retained static pose (what the user sees when pressing Play).
  *
  * The figure is relocated to the displayed position with the chosen hand planes (Figure.startingFrom), so its
  * holds, planes and elbows come from the same HoldSolver path as the static view; the player gets a lead-in from
  * the static feet (weight centred) to the first step, and carries the heel states through the dance. The steps
  * themselves are offsets from the start anchors and start spots of the position, so they land relative to the
  * start pose.
  */
object PlayStart:

  def player(
      figure: Figure,
      timing: Timing,
      position: Position,
      planes: HandPlanes = HandPlanes.Auto,
      heels: CoupleHeels = CoupleHeels.Flat
  ): Either[List[ValidationError], TimelinePlayer] =
    Timeline.compile(figure.startingFrom(position, planes), timing).map { timeline =>
      TimelinePlayer(
        timeline,
        SimpleBodySolver(),
        Some(LeadIn(StaticPose.footPose(position, Dancer.Leader), StaticPose.footPose(position, Dancer.Follower))),
        heels
      )
    }
