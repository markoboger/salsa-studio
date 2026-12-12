package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class SilentModeSpec extends AnyFunSuite with Matchers:

  test("without the query flag and without a stored value, silent mode is off") {
    SilentMode.fromQuery("") shouldBe None
    SilentMode.fromQuery("?figure=Cucaracha") shouldBe None
    SilentMode.enabled("", None) shouldBe false
    SilentMode.enabled("?bpm=140", None) shouldBe false
  }

  test("the query flag ?silent=1 switches silent mode on") {
    SilentMode.fromQuery("?silent=1") shouldBe Some(true)
    SilentMode.enabled("?silent=1", None) shouldBe true
    SilentMode.enabled("?figure=Cucaracha&silent=1&bpm=140", None) shouldBe true
    SilentMode.enabled("silent=true", None) shouldBe true
    SilentMode.enabled("?silent", None) shouldBe true
  }

  test("?silent=0 switches silent mode off") {
    SilentMode.fromQuery("?silent=0") shouldBe Some(false)
    SilentMode.enabled("?silent=0", None) shouldBe false
    SilentMode.enabled("?silent=false", None) shouldBe false
  }

  test("a stored localStorage value salsa-studio:silent = 1 switches silent mode on when the URL has no flag") {
    SilentMode.StorageKey shouldBe "salsa-studio:silent"
    SilentMode.enabled("", Some("1")) shouldBe true
    SilentMode.enabled("?figure=Guapea", Some("true")) shouldBe true
    SilentMode.enabled("", Some("0")) shouldBe false
    SilentMode.enabled("", Some("")) shouldBe false
  }

  test("the query flag wins over the stored value") {
    SilentMode.enabled("?silent=0", Some("1")) shouldBe false
    SilentMode.enabled("?silent=1", Some("0")) shouldBe true
  }

  test("a parameter that merely contains silent is not the flag") {
    SilentMode.fromQuery("?notsilent=1&silently=1") shouldBe None
  }

  test("in silent mode every output gain is forced to 0") {
    SilentMode.outputGain(true, 1.0) shouldBe 0.0
    SilentMode.outputGain(true, 0.35) shouldBe 0.0
    SilentMode.outputGain(true, 0.0) shouldBe 0.0
  }

  test("outside silent mode the output gains are unchanged") {
    SilentMode.outputGain(false, 1.0) shouldBe 1.0
    SilentMode.outputGain(false, 0.35) shouldBe 0.35
    val mutes = SoundMutes()
    SilentMode.outputGain(false, mutes.musicMasterGain) shouldBe 1.0
    SilentMode.outputGain(false, mutes.toggleMusic.musicMasterGain) shouldBe 0.0
  }

  test("silent mode does not change the persisted sound settings") {
    val state = SoundState(SoundMutes(musicMuted = false, metronomeMuted = true), CountVoice.Default, Mixer())
    val encoded = SoundState.encode(state)
    encoded should not include "silent"
    SoundState.StorageKey should not be SilentMode.StorageKey
    // forcing the gains leaves the state (and what is stored) exactly as it was
    SilentMode.outputGain(true, state.mutes.musicMasterGain) shouldBe 0.0
    SoundState.encode(state) shouldBe encoded
    SoundState.decode(encoded) shouldBe Some(state)
    state.mutes.musicMuted shouldBe false
  }
