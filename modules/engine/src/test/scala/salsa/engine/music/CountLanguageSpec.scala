package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.BeatClock

class CountLanguageSpec extends AnyFunSuite with Matchers:
  test("each language maps to its own clip folder and clip files for the counts 1..8") {
    CountLanguage.values.toVector shouldBe Vector(CountLanguage.German, CountLanguage.Spanish)
    CountLanguage.German.folder shouldBe "count-de"
    CountLanguage.Spanish.folder shouldBe "count-es"
    CountLanguage.German.clipPath(1) shouldBe "count-de/count-1.wav"
    CountLanguage.Spanish.clipPath(8) shouldBe "count-es/count-8.wav"
    CountLanguage.clipPaths(CountLanguage.Spanish) shouldBe (1 to 8).map(n => s"count-es/count-$n.wav").toVector
    val all = CountLanguage.values.toVector.flatMap(CountLanguage.clipPaths)
    all.size shouldBe 16
    all.distinct.size shouldBe 16
    an[IllegalArgumentException] should be thrownBy CountLanguage.German.clipPath(0)
    an[IllegalArgumentException] should be thrownBy CountLanguage.Spanish.word(9)
  }

  test("the words: German is unchanged, Spanish is uno ... ocho") {
    CountLanguage.German.words shouldBe CountVoice.Words
    CountLanguage.Spanish.words shouldBe Vector("uno", "dos", "tres", "cuatro", "cinco", "seis", "siete", "ocho")
    (1 to 8).map(CountLanguage.Spanish.word) shouldBe CountLanguage.Spanish.words
    CountLanguage.German.word(5) shouldBe "fünf"
  }

  test("codes and labels; lookup by code is lenient and unknown codes are None") {
    CountLanguage.German.code shouldBe "de"
    CountLanguage.Spanish.code shouldBe "es"
    CountLanguage.German.label shouldBe "DE"
    CountLanguage.Spanish.label shouldBe "ES"
    CountLanguage.fromCode("es") shouldBe Some(CountLanguage.Spanish)
    CountLanguage.fromCode(" DE ") shouldBe Some(CountLanguage.German)
    CountLanguage.fromCode("fr") shouldBe None
    CountLanguage.fromCode("") shouldBe None
  }

  test("the default voice is German with the existing count pattern; the language changes nothing else") {
    CountVoice.Default.language shouldBe CountLanguage.German
    val es = CountVoice.Default.withLanguage(CountLanguage.Spanish)
    es.language shouldBe CountLanguage.Spanish
    es.enabled shouldBe CountVoice.Default.enabled
    es.masterOn shouldBe CountVoice.Default.masterOn
    (1 to 8).filter(es.speaks) shouldBe empty
    (1 to 8).filter(es.toggleMaster.speaks) shouldBe Vector(1, 2, 3, 5, 6, 7)
    es.withLanguage(CountLanguage.German) shouldBe CountVoice.Default
    // toggles keep the language
    es.toggleCount(4).language shouldBe CountLanguage.Spanish
    es.toggleMaster.language shouldBe CountLanguage.Spanish
    es.toggleMaster.masterGain shouldBe 1.0
    es.toggleMaster.toggleMaster.masterGain shouldBe 0.0
  }

  test("scheduled words carry the voice's language, with the same beats, counts and times in both languages") {
    val clock = BeatClock.start(140, time = 2.0, beat = 0)
    val de = CountVoiceSchedule.eventsBetweenBeats(clock, 0, 16, CountVoice.Default.copy(masterOn = true))
    val es = CountVoiceSchedule.eventsBetweenBeats(clock, 0, 16, CountVoice.Default.copy(masterOn = true).withLanguage(CountLanguage.Spanish))
    de.map(_.language).distinct shouldBe Vector(CountLanguage.German)
    es.map(_.language).distinct shouldBe Vector(CountLanguage.Spanish)
    es.map(e => (e.time, e.beat, e.count)) shouldBe de.map(e => (e.time, e.beat, e.count))
    de.map(_.count) shouldBe Vector(1, 2, 3, 5, 6, 7, 1, 2, 3, 5, 6, 7)
    val inSeconds = CountVoiceSchedule.eventsBetween(clock, 2.0, 2.0 + 16 * 60 / 140.0, CountVoice.Default.copy(masterOn = true).withLanguage(CountLanguage.Spanish))
    inSeconds.map(_.language).distinct shouldBe Vector(CountLanguage.Spanish)
  }

  /** Pumps the cursor every 25 ms like the player; switch(i) gives the voice used at pump i. */
  private def run(pumps: Int, bpm: Double, voiceAt: Int => CountVoice): Vector[VoiceEvent] =
    val clock = BeatClock.start(bpm, 0.0, beat = -1)
    var cur   = VoiceCursor()
    (0 until pumps).toVector.flatMap { i =>
      val (n, ev) = cur.pump(Some(clock), i * 0.025, voiceAt(i)); cur = n; ev
    }

  test("switching mid-playback: words scheduled later use the new language, the beat schedule is unchanged") {
    val all     = CountVoice(enabled = (1 to 8).toSet, masterOn = true)
    val spanish = all.withLanguage(CountLanguage.Spanish)
    val SwitchAt = 400 // pump index (10 s at 140 BPM, a few bars in)
    val plain    = run(1000, 140, _ => all)
    val switched = run(1000, 140, i => if i < SwitchAt then all else spanish)
    // identical beats, counts and times: only the language of the later words differs
    switched.map(e => (e.time, e.beat, e.count)) shouldBe plain.map(e => (e.time, e.beat, e.count))
    switched.map(_.beat) shouldBe switched.map(_.beat).distinct
    val (before, after) = switched.partition(_.language == CountLanguage.German)
    before.nonEmpty shouldBe true
    after.nonEmpty shouldBe true
    after.foreach(_.language shouldBe CountLanguage.Spanish)
    // the languages never interleave: everything before the switch is German, everything after is Spanish
    switched.map(_.language).dropWhile(_ == CountLanguage.German).distinct shouldBe Vector(CountLanguage.Spanish)
    // the first Spanish word is the first one scheduled at or after the switch pump (words in the look-ahead keep German)
    val switchTime = SwitchAt * 0.025
    after.head.time should be >= switchTime
    before.last.time should be < after.head.time
  }

  test("switching back and forth keeps every beat exactly once, also across a tempo change") {
    val all = CountVoice(enabled = (1 to 8).toSet, masterOn = true)
    var clock = BeatClock.start(100, 0.0, beat = -1)
    var cur   = VoiceCursor()
    val got = (0 until 600).toVector.flatMap { i =>
      val now = i * 0.025
      if i == 300 then clock = clock.withBpm(180, now)
      val lang = if (i / 100) % 2 == 0 then CountLanguage.German else CountLanguage.Spanish
      val (n, ev) = cur.pump(Some(clock), now, all.withLanguage(lang)); cur = n; ev
    }
    got.map(_.beat) shouldBe got.map(_.beat).distinct
    got.map(_.count).sliding(2).foreach(p => if p.size == 2 then p(1) shouldBe (p(0) % 8 + 1))
    got.map(_.language).distinct.toSet shouldBe CountLanguage.values.toSet
  }

  test("the language is persisted with the sound state and restored") {
    val s = SoundState(voice = CountVoice.Default.withLanguage(CountLanguage.Spanish))
    SoundState.encode(s) should include("lang=es")
    SoundState.decode(SoundState.encode(s)) shouldBe Some(s)
    SoundState.restore(Some(SoundState.encode(s))).voice.language shouldBe CountLanguage.Spanish
    SoundState.encode(SoundState.Default) should include("lang=de")
    SoundState.restore(Some(SoundState.encode(SoundState.Default))).voice.language shouldBe CountLanguage.German
    // together with every other setting
    val custom = SoundState(mutes = SoundMutes(musicMuted = true), voice = CountVoice(Set(1, 4, 8), masterOn = false, CountLanguage.Spanish),
      mixer = Mixer().toggle(Instrument.Bass))
    SoundState.decode(SoundState.encode(custom)) shouldBe Some(custom)
    SoundState.Default.after(SoundEvent.SetVoice(s.voice)).voice.language shouldBe CountLanguage.Spanish
  }

  test("a stored record without the language field (written before the switch existed) restores German") {
    val old = "v1;musicMuted=true;metronomeMuted=false;voiceMaster=false;counts=1,2,3;off=;solo=;vol="
    val r   = SoundState.restore(Some(old))
    r.voice.language shouldBe CountLanguage.German
    r.voice.masterOn shouldBe false
    r.voice.enabled shouldBe Set(1, 2, 3)
    r.mutes.musicMuted shouldBe true
  }

  test("an unknown or broken language value falls back to German and keeps the other settings") {
    for bad <- List("lang=fr", "lang=", "lang=ES;", "lang=??") do
      val raw = "v1;musicMuted=false;metronomeMuted=true;voiceMaster=true;counts=1,5;" + bad + ";off=;solo=;vol="
      val r   = SoundState.restore(Some(raw))
      r.voice.language shouldBe (if bad == "lang=ES;" then CountLanguage.Spanish else CountLanguage.German)
      r.voice.enabled shouldBe Set(1, 5)
      r.mutes.metronomeMuted shouldBe true
    SoundState.restore(Some("garbage")).voice.language shouldBe CountLanguage.German
    SoundState.restore(None).voice.language shouldBe CountLanguage.German
  }
