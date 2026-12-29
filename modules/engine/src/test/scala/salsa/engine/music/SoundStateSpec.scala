package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite

class SoundStateSpec extends AnyFunSuite:
  private val custom = SoundState(
    mutes = SoundMutes(musicMuted = true, metronomeMuted = true),
    voice = CountVoice(enabled = Set(1, 4, 8), masterOn = false),
    mixer = Mixer().toggle(Instrument.Bass).toggle(Instrument.Piano).toggleSolo(Instrument.Conga).setVolume(Instrument.Clave, 30)
  )

  test("defaults: music and metronome on, count voice master off with 4 and 8 off, all instruments on") {
    val d = SoundState.Default
    assert(!d.mutes.musicMuted && !d.mutes.metronomeMuted)
    assert(d.voice == CountVoice.Default)
    assert(d.mixer == Mixer())
  }

  test("persistence round trip keeps every sound setting") {
    assert(SoundState.decode(SoundState.encode(custom)).contains(custom))
    assert(SoundState.decode(SoundState.encode(SoundState.Default)).contains(SoundState.Default))
    val allCountsOff = SoundState(voice = CountVoice(enabled = Set.empty, masterOn = true))
    assert(SoundState.decode(SoundState.encode(allCountsOff)).contains(allCountsOff))
    for m <- List(SoundMutes(), SoundMutes(musicMuted = true), SoundMutes(metronomeMuted = true), SoundMutes(true, true)) do
      val s = SoundState(mutes = m)
      assert(SoundState.restore(Some(SoundState.encode(s))) == s)
  }

  test("empty or missing storage yields the defaults") {
    assert(SoundState.restore(None) == SoundState.Default)
    assert(SoundState.restore(Some("")) == SoundState.Default)
  }

  test("corrupt storage yields the defaults") {
    for bad <- List("garbage", "v2;musicMuted=true", "{json", ";;;", "musicMuted=true") do
      assert(SoundState.restore(Some(bad)) == SoundState.Default, bad)
  }

  test("a v1 record with broken or unknown fields falls back per field, valid fields are kept") {
    val s = SoundState.restore(Some("v1;musicMuted=true;metronomeMuted=maybe;counts=2,99,x,4;off=Bass,Kazoo;solo=Nope;vol=Piano:500,Clave:abc"))
    assert(s.mutes == SoundMutes(musicMuted = true, metronomeMuted = false))
    assert(s.voice.enabled == Set(2, 4))
    assert(!s.voice.masterOn)
    assert(!s.mixer.isOn(Instrument.Bass) && s.mixer.isOn(Instrument.Piano))
    assert(s.mixer.solo.isEmpty)
    assert(s.mixer.channel(Instrument.Piano).volume == Mixer.DefaultVolume)
  }

  test("tempo change, beat button, Play, Pause, Stop, figure change, re-render and reload leave the sound state") {
    val events = List(SoundEvent.TempoChange, SoundEvent.BeatButton, SoundEvent.Play, SoundEvent.Pause, SoundEvent.Stop,
      SoundEvent.FigureChange, SoundEvent.Rerender, SoundEvent.PageReload)
    for s <- List(SoundState.Default, custom); e <- events do assert(s.after(e) == s, s"$e changed $s")
    assert(events.foldLeft(custom)(_.after(_)) == custom)
  }

  test("only the sound switches change the sound state") {
    assert(SoundState.Default.after(SoundEvent.SetMutes(SoundMutes(musicMuted = true))).mutes.musicMuted)
    assert(SoundState.Default.after(SoundEvent.SetVoice(CountVoice.Default.toggleMaster)).voice.masterOn)
    assert(!SoundState.Default.after(SoundEvent.SetMixer(Mixer().toggle(Instrument.Guiro))).mixer.isOn(Instrument.Guiro))
  }
