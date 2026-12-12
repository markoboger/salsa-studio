package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import Instrument.*

class SoundMutesSpec extends AnyFunSuite with Matchers:
  private def mixer = Mixer().toggle(Conga).toggle(Piano).toggleSolo(Bongos) // Conga, Piano off; Bongos soloed

  test("by default nothing is muted and both master gains are 1") {
    val s = SoundMutes()
    s.musicMuted shouldBe false
    s.metronomeMuted shouldBe false
    s.musicMasterGain shouldBe 1.0
    s.metronomeGain shouldBe 1.0
  }

  test("music master mute silences all eight instruments; the mixer state is not changed") {
    val s = SoundMutes().toggleMusic
    s.musicMasterGain shouldBe 0.0
    Instrument.values.foreach(i => s.effectiveGain(mixer, i) shouldBe 0.0)
    Instrument.values.foreach(i => mixer.targetGain(i) shouldBe Mixer().toggle(Conga).toggle(Piano).toggleSolo(Bongos).targetGain(i))
  }

  test("unmuting restores the previous per-instrument on/off and solo state exactly") {
    val m      = mixer
    val before = Instrument.values.map(i => (m.isOn(i), m.isSoloed(i), m.targetGain(i))).toVector
    val back   = SoundMutes().toggleMusic.toggleMusic
    back.musicMuted shouldBe false
    Instrument.values.map(i => (m.isOn(i), m.isSoloed(i), back.effectiveGain(m, i))).toVector shouldBe before
    m.solo shouldBe Some(Bongos)
  }

  test("changing instruments while muted stays silent, and unmuting shows the new state") {
    val muted   = SoundMutes().toggleMusic
    val changed = mixer.toggle(Guiro).toggleSolo(Bongos).toggle(Clave) // leave solo, switch Clave off
    Instrument.values.foreach(i => muted.effectiveGain(changed, i) shouldBe 0.0)
    val back = muted.toggleMusic
    back.effectiveGain(changed, Guiro) shouldBe changed.targetGain(Guiro)
    back.effectiveGain(changed, Clave) shouldBe 0.0
    back.effectiveGain(changed, Bongos) shouldBe changed.targetGain(Bongos)
  }

  test("the metronome mute is independent of the music mute and the mixer") {
    val s = SoundMutes().toggleMetronome
    s.metronomeGain shouldBe 0.0
    s.musicMasterGain shouldBe 1.0
    Instrument.values.foreach(i => s.effectiveGain(mixer, i) shouldBe mixer.targetGain(i))
    val both = s.toggleMusic
    both.metronomeGain shouldBe 0.0
    both.musicMasterGain shouldBe 0.0
    both.toggleMetronome.metronomeGain shouldBe 1.0
    both.toggleMetronome.musicMasterGain shouldBe 0.0
  }

  test("toggling twice returns to the start") {
    SoundMutes().toggleMusic.toggleMusic shouldBe SoundMutes()
    SoundMutes().toggleMetronome.toggleMetronome shouldBe SoundMutes()
  }

  test("the master fade is soft (longer than the per-instrument fade)") {
    SoundMutes.SoftFadeSeconds should be > Fade.Seconds
    SoundMutes.SoftFadeSeconds should (be >= 0.05 and be <= 0.2)
  }
