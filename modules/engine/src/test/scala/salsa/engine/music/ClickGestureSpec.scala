package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import ClickGesture.*
import Instrument.*

class ClickGestureSpec extends AnyFunSuite with Matchers:
  test("a single click toggles only after the double-click window") {
    val (s1, a1) = State().click(Conga, 1000)
    a1 shouldBe empty
    s1.tick(1000 + WindowMs)._2 shouldBe empty
    val (s2, a2) = s1.tick(1000 + WindowMs + 1)
    a2 shouldBe Vector(Action.Toggle(Conga))
    s2.pending shouldBe None
  }

  test("a double click solos and does not also toggle") {
    val (s1, _)  = State().click(Conga, 1000)
    val (s2, a2) = s1.click(Conga, 1180)
    a2 shouldBe Vector(Action.Solo(Conga))
    s2.tick(5000)._2 shouldBe empty
    val m = applyTo(Mixer(), a2)
    m.solo shouldBe Some(Conga)
    m.isOn(Conga) shouldBe true
  }

  test("two clicks further apart than the window are two toggles") {
    val (s1, _)  = State().click(Piano, 0)
    val (s2, a2) = s1.tick(300)
    a2 shouldBe Vector(Action.Toggle(Piano))
    val (s3, a3) = s2.click(Piano, 400)
    a3 shouldBe empty
    s3.tick(700)._2 shouldBe Vector(Action.Toggle(Piano))
    applyTo(Mixer(), a2 ++ Vector(Action.Toggle(Piano))).isOn(Piano) shouldBe true
  }

  test("a click on another button flushes the held click at once") {
    val (s1, _)  = State().click(Clave, 0)
    val (s2, a2) = s1.click(Bass, 100)
    a2 shouldBe Vector(Action.Toggle(Clave))
    s2.pending.map(_.instrument) shouldBe Some(Bass)
  }

  test("double click, double click again: solo on, solo off; another double click moves the solo") {
    def dbl(s: State, i: Instrument, t: Double) =
      val (a, _) = s.click(i, t); a.click(i, t + 100)
    val (s1, a1) = dbl(State(), Bongos, 0)
    val (s2, a2) = dbl(s1, Bongos, 1000)
    val (s3, a3) = dbl(s2, Bongos, 2000)
    val (_, a4)  = dbl(s3, Clave, 3000)
    val ms = Seq(a1, a2, a3, a4).scanLeft(Mixer())(applyTo).tail
    ms.map(_.solo) shouldBe Seq(Some(Bongos), None, Some(Bongos), Some(Clave))
    ms.forall(m => Instrument.values.forall(m.isOn)) shouldBe true
  }
