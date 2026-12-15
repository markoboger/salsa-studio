package salsa.dsl

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The foot contact of a step (Step = whole foot, Tap = ball, Tipp = toe): an additive annotation of the figure, carried
  * into the timeline frames for the footprints. Figures without annotations are unchanged (BasicStep.scala is untouched).
  */
class FootContactSpec extends AnyFunSuite with Matchers:
  private val basic = BasicStep.figure(Position.Closed)

  private def contacts(t: Timeline, d: Dancer): Vector[FootContact] = t.frames.map(_.dancer(d).contact)

  test("every step of a figure without annotations is a whole-foot step (FootContact.Whole)") {
    for f <- Seq(basic, Guapea.figure(Position.Closed), Cucaracha.figure(Position.Closed), Koordination.figure(Position.Closed)); d <- Dancer.values do
      contacts(Timeline.compileOrThrow(f), d).toSet shouldBe Set(FootContact.Whole)
      f.segments.flatMap(_.contacts) shouldBe empty
  }

  test("withContact marks one count of one dancer; the timeline frame of that count carries it, nothing else changes") {
    val f = basic.withContact(Dancer.Follower, 5, FootContact.Ball)
    val t = Timeline.compileOrThrow(f)
    t.frame(4).follower.contact shouldBe FootContact.Ball
    contacts(t, Dancer.Leader).toSet shouldBe Set(FootContact.Whole)
    contacts(t, Dancer.Follower).zipWithIndex.filter(_._2 != 4).map(_._1).toSet shouldBe Set(FootContact.Whole)
    // feet, weights and steps are exactly those of the plain figure
    val plain = Timeline.compileOrThrow(basic)
    t.frames.map(_.copy(follower = null)) shouldBe plain.frames.map(_.copy(follower = null))
    t.frames.map(_.follower.copy(contact = FootContact.Whole)) shouldBe plain.frames.map(_.follower)
  }

  test("taps and tips mark several counts with Ball and Toe") {
    val t = Timeline.compileOrThrow(basic.taps(Dancer.Leader, 1, 3).tips(Dancer.Follower, 7))
    contacts(t, Dancer.Leader) shouldBe Vector(FootContact.Ball, FootContact.Whole, FootContact.Ball, FootContact.Whole, FootContact.Whole, FootContact.Whole, FootContact.Whole, FootContact.Whole)
    t.frame(6).follower.contact shouldBe FootContact.Toe
  }

  test("the contact moves with its step under On2 (the pattern is shifted by one count)") {
    val t = Timeline.compileOrThrow(basic.taps(Dancer.Leader, 1), Timing.On2)
    val stepFrame = t.frames.indexWhere(_.leader.step.contains(BasicStep.Counts(0).asInstanceOf[Step]))
    t.frame(stepFrame).leader.contact shouldBe FootContact.Ball
    contacts(t, Dancer.Leader).count(_ == FootContact.Ball) shouldBe 1
  }

  test("a pause has no foot contact, and counts outside the figure are rejected") {
    an[IllegalArgumentException] should be thrownBy basic.withContact(Dancer.Leader, 4, FootContact.Ball)
    an[IllegalArgumentException] should be thrownBy basic.withContact(Dancer.Leader, 0, FootContact.Ball)
    an[IllegalArgumentException] should be thrownBy basic.withContact(Dancer.Leader, 9, FootContact.Toe)
  }

  test("setting Whole again removes the annotation: the figure equals the plain one") {
    basic.taps(Dancer.Follower, 5).withContact(Dancer.Follower, 5, FootContact.Whole) shouldBe basic
  }

  test("contacts survive repeat, andThen and moving the figure into another position") {
    val f = basic.tips(Dancer.Leader, 5)
    val r = Timeline.compileOrThrow(f.repeat(2))
    Seq(4, 12).map(r.frame(_).leader.contact) shouldBe Seq(FootContact.Toe, FootContact.Toe)
    val a = basic andThen basic.taps(Dancer.Leader, 3)
    a.contactAt(Dancer.Leader, 2) shouldBe FootContact.Whole
    a.contactAt(Dancer.Leader, 10) shouldBe FootContact.Ball
    a.withContact(Dancer.Follower, 9, FootContact.Toe).contactAt(Dancer.Follower, 8) shouldBe FootContact.Toe
    f.in(Position.Open).contactAt(Dancer.Leader, 4) shouldBe FootContact.Toe
    f.startingFrom(Position.Cuddle).contactAt(Dancer.Leader, 4) shouldBe FootContact.Toe
  }

  test("for a follower with her own track (followerDances) the follower's slot decides whether a count has a contact") {
    val g = Guapea.figure(Position.Closed) // she dances the BasicStep: her count 4 is a pause
    an[IllegalArgumentException] should be thrownBy g.withContact(Dancer.Follower, 4, FootContact.Ball)
    Timeline.compileOrThrow(g.taps(Dancer.Follower, 1)).frame(0).follower.contact shouldBe FootContact.Ball
  }

  test("contactAt outside the figure is Whole") {
    basic.contactAt(Dancer.Leader, -1) shouldBe FootContact.Whole
    basic.contactAt(Dancer.Leader, 99) shouldBe FootContact.Whole
  }
