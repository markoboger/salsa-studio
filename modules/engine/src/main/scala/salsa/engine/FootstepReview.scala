package salsa.engine

import salsa.dsl.*

/** Why a video / capture footstep is flagged for review instead of being drawn. */
enum FootstepReviewReason:
  /** The foot is not the one the default footstep rule expects for this footstep number. */
  case OtherFoot
  /** A mark on a pause count (4 or 8), where salsa has no footstep. */
  case PauseCount

/** One footstep found by the video-driven MoCap analysis that does not follow the default footstep rule (FootstepRule)
  * and is not marked as an exception: not drawn on the floor by default, collected for review.
  *
  * number: the footstep sequence number within its bar; count: the count 1..8; beat: the unwrapped beat.
  * expected: the foot the rule expects (None on a pause count).
  */
final case class FootstepReview(dancer: Dancer, foot: Foot, number: Int, count: Int, beat: Int, expected: Option[Foot],
    reason: FootstepReviewReason)

/** Footsteps kept for drawing and the ones flagged for review. */
final case class FootstepCheck(shown: Vector[Footprint], review: Vector[FootstepReview])

/** Applies the default salsa footstep rule (FootstepRule) to the footprints of the video-driven MoCap analysis: only
  * footsteps matching the rule, or marked as exceptions, are drawn; the others go to the review list.
  */
object FootstepReview:
  /** Is (dancer, count 1..8) marked as an exception in the figure? */
  type Exceptions = (Dancer, Int) => Boolean

  val NoExceptions: Exceptions = (_, _) => false

  /** The exceptions marked in a figure (Step.exception), by dancer and figure count 1..8. */
  def exceptionsOf(timeline: Timeline): Exceptions =
    val marked = FootstepRule.footsteps(timeline).filter(_.exception).map(s => (s.dancer, s.count)).toSet
    (d, c) => marked.contains((d, Math.floorMod(c - 1, 8) + 1))

  /** The DSL footprints of the video-driven Basic Step: a footprint is a footstep of its dancer on each of its beats; it
    * is drawn when one of them follows the rule or is an exception, otherwise it is flagged for review.
    */
  def checkDsl(prints: Vector[Footprint], timeline: Timeline): FootstepCheck =
    check(prints) { (fp, k) =>
      FootstepRule.footstepAt(timeline, k, fp.dancer).map(s => (s.number, s.count, s.exception))
    }

  /** The footprints of a captured motion without a DSL step list (Crossbody Lead): footstep numbers from the count grid
    * (FootstepRule.numberOfCount). Stance marks only show where the weight foot stands now, they are no footstep.
    */
  def checkCaptured(prints: Vector[Footprint], exceptions: Exceptions = NoExceptions): FootstepCheck =
    val (stances, steps) = prints.partition(_.stance)
    val c = check(steps) { (fp, k) =>
      val count = MotionFootprints.countOf(k)
      Some(FootstepRule.numberOfCount(count).getOrElse(FootstepRule.positionNumberOfCount(count)), count,
        exceptions(fp.dancer, count))
    }
    // a stance mark stays only on a spot that is still drawn
    val kept = stances.filter(s => c.shown.exists(o => o.dancer == s.dancer && o.foot == s.foot &&
      (o.center - s.center).length < MotionFootprints.SameSpot) ||
      s.counts.forall(count => FootstepRule.numberOfCount(count).exists(n => FootstepRule.matches(s.dancer, n, s.foot)) ||
        exceptions(s.dancer, count)))
    FootstepCheck(c.shown ++ kept, c.review)

  private def check(prints: Vector[Footprint])(stepOf: (Footprint, Int) => Option[(Int, Int, Boolean)]): FootstepCheck =
    val review = Vector.newBuilder[FootstepReview]
    val shown = prints.filter { fp =>
      val judged = fp.beats.zip(fp.counts.padTo(fp.beats.size, 0)).flatMap { (k, _) =>
        stepOf(fp, k).map((n, count, exc) => (k, n, count, exc))
      }
      if judged.isEmpty then true
      else
        val ok = judged.filter((_, n, count, exc) => exc || (FootstepRule.numberOfCount(count).isDefined &&
          FootstepRule.matches(fp.dancer, n, fp.foot)))
        if ok.nonEmpty then true
        else
          judged.foreach { (k, n, count, _) =>
            val pause = FootstepRule.numberOfCount(count).isEmpty
            review += FootstepReview(fp.dancer, fp.foot, n, count, k, if pause then None else Some(FootstepRule.expectedFoot(fp.dancer, n)),
              if pause then FootstepReviewReason.PauseCount else FootstepReviewReason.OtherFoot)
          }
          false
    }
    FootstepCheck(shown, review.result().distinct)
