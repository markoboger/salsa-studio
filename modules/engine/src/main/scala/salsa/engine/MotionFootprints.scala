package salsa.engine

import salsa.dsl.*

/** Where a rendered foot's sole lies on the floor: the centre of the sole (world XZ) and the direction the foot points
  * (world yaw, Three.js rotation.y).
  */
final case class SoleMark(center: Vec2, yaw: Double, soleY: Double = 0.0)

/** Foot markers (footprints, FootprintView) placed under the soles of the rendered SMPL-X feet instead of under the
  * mannequins' DSL feet. Pure.
  *
  * The sole centre of a foot is the ankle joint plus a fixed offset in the ankle's own frame (the bind pose has identity
  * joint rotations). The offsets are the centroids of the sole vertices (the lowest 12 mm) of the shoe meshes of the
  * clothed SMPL-X GLBs, and of the foot vertices of the bare SMPL-X GLBs, measured in the ankle frame of the bind pose
  * (numpy over the GLBs; the basic and crossbody GLBs agree within 2 mm).
  */
object MotionFootprints:
  /** Sole centre relative to the ankle joint, in the ankle frame: clothed (shoes) and bare feet. */
  val ClothedOffsets: Map[(Dancer, Foot), Vec3] = Map(
    (Dancer.Leader, Foot.Left)    -> Vec3(0.0338, -0.0910, 0.0760),
    (Dancer.Leader, Foot.Right)   -> Vec3(-0.0178, -0.0877, 0.0676),
    (Dancer.Follower, Foot.Left)  -> Vec3(0.0320, -0.0846, 0.0352),
    (Dancer.Follower, Foot.Right) -> Vec3(-0.0161, -0.0818, 0.0262)
  )
  val BareOffsets: Map[(Dancer, Foot), Vec3] = Map(
    (Dancer.Leader, Foot.Left)    -> Vec3(0.0442, -0.0797, 0.1152),
    (Dancer.Leader, Foot.Right)   -> Vec3(-0.0276, -0.0765, 0.1056),
    (Dancer.Follower, Foot.Left)  -> Vec3(0.0438, -0.0740, 0.1106),
    (Dancer.Follower, Foot.Right) -> Vec3(-0.0278, -0.0712, 0.1015)
  )

  def soleOffset(dancer: Dancer, foot: Foot, clothed: Boolean): Vec3 =
    (if clothed then ClothedOffsets else BareOffsets)((dancer, foot))

  private def yawQuat(yaw: Double): Quat = Quat(0, math.sin(yaw / 2), 0, math.cos(yaw / 2))

  /** The sole mark of a foot whose ankle is at ankle with world rotation ankleRotation. */
  def soleMark(ankle: Vec3, ankleRotation: Quat, offset: Vec3): SoleMark =
    val sole    = ankle + ankleRotation.rotate(offset)
    val forward = ankleRotation.rotate(Vec3(offset.x, 0, offset.z)) // ankle -> sole centre, turned with the foot
    SoleMark(Vec2(sole.x, sole.z), math.atan2(forward.x, forward.z), sole.y)

  /** The sole marks of both feet of a posed SMPL-X dancer standing at placement (world coordinates). */
  def soles(skeleton: SmplxSkeleton, placement: Placement, pose: SmplxPose, dancer: Dancer,
      clothed: Boolean): Map[Foot, SoleMark] =
    val j    = SmplxRetarget.joints(skeleton, pose)
    val turn = yawQuat(placement.yaw)
    Seq(Foot.Left, Foot.Right).map { foot =>
      val side  = if foot == Foot.Left then "Left" else "Right"
      val i     = skeleton.index(side + "Foot")
      val ankle = Vec3.toWorld(placement, j(i))
      foot -> soleMark(ankle, turn * j.rotations(i), soleOffset(dancer, foot, clothed))
    }.toMap

  /** The sole marks of the video-driven Basic Step at a count position (both dancers, feet grounded like the viewer). */
  def videoBasicStepSoles(steps: VideoBasicStep, position: Double, clothed: Boolean): Map[(Dancer, Foot), SoleMark] =
    val (l, f) = steps.frames(position)
    val ls = soles(SmplxNeutral.Leader, l.placement, SmplxGrounding.grounded(SmplxNeutral.Leader, l.pose), Dancer.Leader, clothed)
    val fs = soles(SmplxNeutral.Follower, f.placement, SmplxGrounding.grounded(SmplxNeutral.Follower, f.pose), Dancer.Follower, clothed)
    ls.map((k, v) => (Dancer.Leader, k) -> v) ++ fs.map((k, v) => (Dancer.Follower, k) -> v)

  /** The same footprints with every mark moved under the sole of its foot at its landing beat.
    * When a DSL-merged mark (e.g. counts 2 and 7) actually lands at distinct spots (>= SameSpot apart) in the real
    * motion, it is split so every count sits accurately under the rendered shoe instead of inheriting another count's
    * spot; marks within SameSpot stay merged and snap to the landed/stance beat's sole when active.
    */
  def relocate(
      prints: Vector[Footprint],
      soleAt: (Dancer, Foot, Int) => Option[SoleMark],
      landedBeat: Option[Int] = None
  ): Vector[Footprint] =
    prints.flatMap { fp =>
      if fp.beats.size <= 1 then
        val moved = fp.beats.headOption.flatMap(k => soleAt(fp.dancer, fp.foot, k)) match
          case Some(s) => fp.copy(center = s.center, yaw = s.yaw)
          case None    => fp
        Vector(moved)
      else
        val pairs = fp.beats.zip(fp.counts.padTo(fp.beats.size, fp.counts.headOption.getOrElse(1)))
        val resolved = pairs.flatMap { (k, cnt) =>
          soleAt(fp.dancer, fp.foot, k).map(s => (k, cnt, s))
        }
        if resolved.isEmpty then Vector(fp)
        else
          // cluster beats whose real soles are within SameSpot
          val clusters = resolved.foldLeft(Vector.empty[Vector[(Int, Int, SoleMark)]]) { (acc, item) =>
            acc.indexWhere(c => (c.head._3.center - item._3.center).length < SameSpot) match
              case -1 => acc :+ Vector(item)
              case i  => acc.updated(i, acc(i) :+ item)
          }
          if clusters.size == 1 then
            val chosen = landedBeat.flatMap(lb => resolved.find(_._1 == lb)).getOrElse(resolved.head)
            val orderedBeats = chosen._1 +: fp.beats.filterNot(_ == chosen._1)
            Vector(fp.copy(beats = orderedBeats, center = chosen._3.center, yaw = chosen._3.yaw))
          else
            val lb = landedBeat.getOrElse(fp.beats.head)
            val stanceBeat = if fp.stance then resolved.filter(_._1 <= lb).map(_._1).maxOption.orElse(Some(resolved.head._1)) else None
            val nextBeat   = if fp.next then resolved.filter(_._1 > lb).map(_._1).minOption else None
            clusters.map { cl =>
              val chosen = cl.find(_._1 == lb).getOrElse(cl.head)
              val beats  = chosen._1 +: cl.map(_._1).filterNot(_ == chosen._1)
              val counts = cl.map(_._2).distinct
              val isStance = stanceBeat.exists(beats.contains)
              val isNext   = nextBeat.exists(beats.contains)
              val status   = if beats.exists(_ <= lb) then FootprintStatus.Completed else FootprintStatus.Planned
              val keys = beats.map(k =>
                fp.keys.headOption.map(_.copy(cycleBeat = Math.floorMod(k, Counts)))
                  .getOrElse(FootprintKey("", Timing.On1, fp.dancer, Math.floorMod(k, Counts)))
              ).distinct
              fp.copy(
                counts = counts,
                beats = beats,
                center = chosen._3.center,
                yaw = chosen._3.yaw,
                status = status,
                keys = keys,
                stance = isStance,
                next = isNext
              )
            }
    }

  val Counts: Int = 8

  def countOf(beat: Int): Int = Math.floorMod(beat, Counts) + 1

  /** Distance (m) within which two marks of one foot are the same spot. */
  val SameSpot: Double = 0.04

  /** Opacity of the completed (danced) footprints of the current 8-count: filled and dark, less transparent than the
    * upcoming outlines.
    */
  val CompletedStrength: Double = 0.8

  /** Opacity of the outline of an upcoming step that is ahead counts in the future (1 = the next count): clearest for
    * the nearest step, fainter the further ahead.
    */
  def upcomingStrength(ahead: Int): Double = math.max(0.22, 0.95 - 0.10 * (ahead - 1))

  /** The beats of the 8-count (bar) on screen: the bar of the landed beat (beat < 0: the first bar). */
  def barBeats(beat: Double): Vector[Int] =
    val k     = math.max(0, Footprints.landedBeat(beat))
    val start = (k / Counts) * Counts
    Vector.range(start, start + Counts)

  /** A foot counts as moving to a new spot when its sole is at least this far (m) from where it stood on the count before. */
  val StepDistance: Double = 0.06

  /** Footprints of a captured motion without a DSL step list (the Crossbody Lead capture): only the footprints of the
    * one 8-count (bar) on screen. Within that bar, for both feet of both dancers, a footprint is placed where a foot
    * stands on a count: the count it arrived there (it moved at least StepDistance since the count before), plus the
    * spot each foot stands on at the bar's first count. Counts of the bar up to and including the landed count are
    * Completed (danced), later counts of the bar Planned (upcoming). Marks of one foot on the same spot are one
    * footprint with all its counts. The stance mark of a dancer is the foot whose sole is lower on the landed count.
    */
  def captured(figure: String, beat: Double, soleAt: (Dancer, Foot, Int) => SoleMark,
      timing: Timing = Timing.On1): Vector[Footprint] =
    def mark(k: Int, dancer: Dancer, foot: Foot, status: FootprintStatus): Footprint =
      val s = soleAt(dancer, foot, k)
      Footprint(dancer, foot, Vector(countOf(k)), Vector(k), s.center, s.yaw, FootContact.Whole, status,
        Vector(FootprintKey(figure, timing, dancer, Math.floorMod(k, Counts))))
    val landed = Footprints.landedBeat(beat)
    val bar    = barBeats(beat)
    Dancer.values.toVector.flatMap { dancer =>
      val feet = Vector(Foot.Left, Foot.Right)
      def arrives(k: Int, foot: Foot): Boolean =
        k == bar.head || k <= 0 ||
          (soleAt(dancer, foot, k).center - soleAt(dancer, foot, k - 1).center).length >= StepDistance
      val marks = bar.flatMap { k =>
        feet.filter(arrives(k, _)).map { foot =>
          if k <= landed then mark(k, dancer, foot, FootprintStatus.Completed).copy(strength = CompletedStrength)
          else mark(k, dancer, foot, FootprintStatus.Planned).copy(strength = upcomingStrength(k - landed))
        }
      }
      // one mark per foot and spot: a spot that is danced and later planned again in the bar is drawn as danced
      val merged = marks.foldLeft(Vector.empty[Footprint]) { (acc, m) =>
        acc.indexWhere(o => o.foot == m.foot && (o.center - m.center).length < SameSpot) match
          case -1 => acc :+ m
          case i =>
            val o = acc(i)
            val keep = if o.status == FootprintStatus.Completed then o else m
            acc.updated(i, keep.copy(counts = (o.counts ++ m.counts).distinct.sorted, beats = (o.beats ++ m.beats).distinct,
              keys = (o.keys ++ m.keys).distinct))
      }
      // the next upcoming step of the dancer: the first planned count of the bar
      val nextBeat = merged.filter(_.status == FootprintStatus.Planned).flatMap(_.beats.filter(_ > landed)).minOption
      val withNext = merged.map(fp => if nextBeat.exists(fp.beats.contains) && fp.status == FootprintStatus.Planned then fp.copy(next = true) else fp)
      if landed < 0 then withNext
      else
        val lower = feet.minBy(f => soleAt(dancer, f, landed).soleY)
        val s     = mark(landed, dancer, lower, FootprintStatus.Completed)
        withNext.indexWhere(fp => fp.foot == lower && (fp.center - s.center).length < SameSpot) match
          case -1 => withNext :+ s.copy(stance = true, strength = Footprints.StanceStrength)
          case i  =>
            val o = withNext(i)
            withNext.updated(i, o.copy(beats = landed +: o.beats.filterNot(_ == landed), stance = true, status = FootprintStatus.Completed, strength = Footprints.StanceStrength, center = s.center, yaw = s.yaw))
    }
  /** Footprints of one foot on the same spot become one mark with all their counts. */
  def merge(prints: Vector[Footprint]): Vector[Footprint] =
    prints.foldLeft(Vector.empty[Footprint]) { (acc, p) =>
      acc.indexWhere(o => o.dancer == p.dancer && o.foot == p.foot && (o.center - p.center).length < SameSpot) match
        case -1 => acc :+ p
        case i =>
          val o = acc(i)
          acc.updated(i, o.copy(counts = (o.counts ++ p.counts).distinct, beats = (o.beats ++ p.beats).distinct,
            keys = (o.keys ++ p.keys).distinct))
    }
