package salsa.dsl

import scala.util.hashing.MurmurHash3

/** Test helper: a stable digest of what a compiled timeline says about the feet (frames, positions, placements, feet, weight, step). */
object TimelineDigest:
  def feet(t: Timeline): String =
    t.frames.map { fr =>
      def d(x: DancerFrame) = s"${x.placement}|${x.left}|${x.right}|${x.weight}|${x.step}"
      s"${fr.beat}/${fr.count}/${fr.position}/L:${d(fr.leader)}/F:${d(fr.follower)}"
    }.mkString(";")

  def hash(t: Timeline): Int = MurmurHash3.stringHash(t.figureName + "|" + t.timing + "|" + feet(t))

  /** Legacy figures exercising every kind of step, written without the follower track. */
  def legacyFigures: List[(String, Figure)] = List(
    "BasicStep"    -> BasicStep.figure(Position.Closed),
    "Koordination" -> Koordination.figure(Position.Closed),
    "breaks" -> figure("breaks", Position.Closed)(LF.forward, RF.replace, LF.close, pause, RF.back, LF.replace, RF.close, pause),
    "mixed" -> figure("mixed", Position.Closed)(LF.side, RF.rock, LF.home, pause, RF.cells(-1.5), LF.rock, RF.bothHome, pause),
    "two bars" -> (figure("a", Position.Closed)(LF.forward, RF.replace, LF.back, pause, RF.back, LF.replace, RF.forward, pause)
      andThen figure("b", Position.Open)(LF.back, RF.rock, LF.close, pause, RF.forward, LF.rock, RF.close, pause)),
    "repeated" -> BasicStep.figure(Position.Closed).repeat(2)
  )

  /** One line per (figure, position, timing): "name position timing hash" (or the validation errors' hash when it does not compile). */
  def lines: List[String] =
    for (n, f) <- legacyFigures; p <- Position.values.toList; t <- Timing.values.toList yield
      val c = Timeline.compile(f.startingFrom(p), t)
      s"$n $p $t " + c.fold(e => "invalid:" + MurmurHash3.stringHash(e.toString), tl => hash(tl).toString)
