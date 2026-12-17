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

  /** The same footprints with every mark moved under the sole of its foot at its landing beat (the first beat of a
    * merged mark). Marks whose sole is unknown stay where they are.
    */
  def relocate(prints: Vector[Footprint], soleAt: (Dancer, Foot, Int) => Option[SoleMark]): Vector[Footprint] =
    prints.map { fp =>
      fp.beats.headOption.flatMap(k => soleAt(fp.dancer, fp.foot, k)) match
        case Some(s) => fp.copy(center = s.center, yaw = s.yaw)
        case None    => fp
    }

  val Counts: Int = 8

  def countOf(beat: Int): Int = Math.floorMod(beat, Counts) + 1

  /** Distance (m) within which two marks of one foot are the same spot. */
  val SameSpot: Double = 0.04

  /** Footprints of a captured motion without a DSL step list (the Crossbody Lead capture): both feet of both dancers
    * where their soles are on every count of the rolling window of Footprints (planned: the next 8 counts; danced: the
    * landed count and up to DancedShown - 1 before it, none before beat 0). Marks of one foot on the same spot are one
    * footprint with all its counts. The stance mark of a dancer is the foot whose sole is lower on the landed count.
    */
  def captured(figure: String, beat: Double, soleAt: (Dancer, Foot, Int) => SoleMark,
      timing: Timing = Timing.On1): Vector[Footprint] =
    def mark(k: Int, dancer: Dancer, foot: Foot, status: FootprintStatus): Footprint =
      val s = soleAt(dancer, foot, k)
      Footprint(dancer, foot, Vector(countOf(k)), Vector(k), s.center, s.yaw, FootContact.Whole, status,
        Vector(FootprintKey(figure, timing, dancer, Math.floorMod(k, Counts))))
    val landed = Footprints.landedBeat(beat)
    Dancer.values.toVector.flatMap { dancer =>
      val feet = Vector(Foot.Left, Foot.Right)
      val planned = merge(Footprints.plannedBeats(beat).flatMap(k => feet.map(mark(k, dancer, _, FootprintStatus.Planned))))
        .zipWithIndex.map((fp, rank) => fp.copy(strength = Footprints.plannedStrength(rank / 2)))
      val dancedBeats = Footprints.dancedBeats(beat).take(Footprints.DancedShown)
      val danced = merge(dancedBeats.flatMap(k => feet.map(mark(k, dancer, _, FootprintStatus.Completed))))
        .zipWithIndex.map((fp, age) => fp.copy(strength = Footprints.dancedStrength(age / 2)))
      val all = danced.foldLeft(planned) { (acc, d) =>
        acc.indexWhere(fp => fp.foot == d.foot && (fp.center - d.center).length < SameSpot) match
          case -1 => acc :+ d
          case i  => acc.updated(i, acc(i).copy(keys = (acc(i).keys ++ d.keys).distinct))
      }
      if landed < 0 then all
      else
        val lower = feet.minBy(f => soleAt(dancer, f, landed).soleY)
        val s     = mark(landed, dancer, lower, FootprintStatus.Completed)
        all.indexWhere(fp => fp.foot == lower && (fp.center - s.center).length < SameSpot) match
          case -1 => all :+ s.copy(stance = true, strength = Footprints.StanceStrength)
          case i  => all.updated(i, all(i).copy(stance = true, strength = Footprints.StanceStrength))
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
