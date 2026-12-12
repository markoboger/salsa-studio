package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import Instrument.*

class MixerSpec extends AnyFunSuite with Matchers:
  test("by default all eight instruments are on and audible, no solo") {
    val m = Mixer()
    Instrument.values.toVector.map(_.label) shouldBe Vector("Clave", "Conga", "Cowbell", "Güiro", "Bongos", "Timbales", "Bass", "Piano")
    Instrument.values.foreach { i => m.audible(i) shouldBe true; m.isDimmed(i) shouldBe false }
    m.solo shouldBe None
  }

  test("a single click toggles on/off and the fade target follows") {
    val m = Mixer().toggle(Conga)
    m.isOn(Conga) shouldBe false
    m.audible(Conga) shouldBe false
    m.targetGain(Conga) shouldBe 0.0
    m.toggle(Conga).targetGain(Conga) shouldBe (Conga.level * Mixer.DefaultVolume / 100.0) +- 1e-12
    m.audible(Clave) shouldBe true
  }

  test("volume 0 is silent, the target gain scales with the volume") {
    val m = Mixer().setVolume(Piano, 0)
    m.audible(Piano) shouldBe false
    m.setVolume(Piano, 50).targetGain(Piano) shouldBe (Piano.level * 0.5) +- 1e-12
    m.setVolume(Piano, 300).channel(Piano).volume shouldBe 100
    m.setVolume(Piano, -5).channel(Piano).volume shouldBe 0
  }

  test("audible = on && volume > 0 && (no solo || soloed), for every combination") {
    for on <- Seq(true, false); vol <- Seq(0, 40); solo <- Seq(None, Some(Bass), Some(Clave)) do
      val m = Mixer().setOn(Bass, on).setVolume(Bass, vol).copy(solo = solo)
      m.audible(Bass) shouldBe (on && vol > 0 && solo.forall(_ == Bass))
  }

  test("double click enters solo: only that instrument is audible, the others are dimmed") {
    val m = Mixer().toggleSolo(Bongos)
    m.solo shouldBe Some(Bongos)
    m.isSoloed(Bongos) shouldBe true
    Instrument.values.filterNot(_ == Bongos).foreach { i => m.audible(i) shouldBe false; m.isDimmed(i) shouldBe true; m.targetGain(i) shouldBe 0.0 }
    m.audible(Bongos) shouldBe true
    m.isDimmed(Bongos) shouldBe false
  }

  test("double click on the soloed instrument again leaves solo; the on/off states are kept") {
    val m = Mixer().toggle(Guiro).toggleSolo(Bongos).toggleSolo(Bongos)
    m.solo shouldBe None
    m.isOn(Guiro) shouldBe false
    m.audible(Clave) shouldBe true
  }

  test("double click on another instrument moves the solo to it") {
    val m = Mixer().toggleSolo(Bongos).toggleSolo(Clave)
    m.solo shouldBe Some(Clave)
    m.audible(Clave) shouldBe true
    m.audible(Bongos) shouldBe false
  }

  test("soloing an instrument that is off switches it on") {
    val m = Mixer().toggle(Timbales).toggleSolo(Timbales)
    m.isOn(Timbales) shouldBe true
    m.audible(Timbales) shouldBe true
  }

  test("a single click during solo toggles that instrument and keeps the solo") {
    val m = Mixer().toggleSolo(Bass).toggle(Piano)
    m.solo shouldBe Some(Bass)
    m.isOn(Piano) shouldBe false
    m.toggle(Piano).audible(Piano) shouldBe false // still silent: Bass is soloed
    val off = m.toggle(Bass)
    off.solo shouldBe Some(Bass)
    off.audible(Bass) shouldBe false
    Instrument.values.foreach(i => off.audible(i) shouldBe false)
    off.clearSolo.audible(Clave) shouldBe true
  }

  test("the fade ramps linearly to the target within 10-20 ms") {
    Fade.Seconds should (be >= 0.010 and be <= 0.020)
    val r = Fade.ramp(2.0, 0.6, 0.0)
    r.gainAt(1.9) shouldBe 0.6
    r.gainAt(2.0 + Fade.Seconds / 2) shouldBe 0.3 +- 1e-9
    r.gainAt(2.0 + Fade.Seconds) shouldBe 0.0
    r.gainAt(3.0) shouldBe 0.0
  }
