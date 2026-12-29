package salsa.engine

import org.scalatest.funsuite.AnyFunSuite
import scala.scalajs.js
import salsa.engine.music.*

class StudioDefaultsSpec extends AnyFunSuite:
  test("fresh start: music on with No Frills Cumbia, metronome on and spoken counts off") {
    for s <- List(SoundState.Default, SoundState.restore(None), SoundState.restore(Some("v1"))) do
      assert(!s.mutes.musicMuted)
      assert(s.mutes.musicMasterGain == 1.0)
      assert(!s.mutes.metronomeMuted)
      assert(s.mutes.metronomeGain == 1.0)
      assert(!s.voice.masterOn)
      assert(s.voice.masterGain == 0.0)

    val cumbia = MusicMode.Song("no-frills-cumbia")
    assert(MusicMode.Default == cumbia)
    assert(MusicMode.Default.code == "song:no-frills-cumbia")
    assert(MusicMode.parse("") == cumbia)

    val fs = js.Dynamic.global.require("fs")
    val songs = SongCatalog.decode(fs.readFileSync("web/public/music/songs.json", "UTF-8").asInstanceOf[String])
    val song = songs(songs.length - 2)
    assert(MusicMode.Song(song.id) == MusicMode.Default)
    assert(song.title == "No Frills Cumbia")
    assert(song.audio == "music/no-frills-cumbia.m4a")
    assert(fs.existsSync("web/public/" + song.audio).asInstanceOf[Boolean])
    assert(MusicSync.effectiveMode(MusicMode.Default, hasClipAudio = true, hasSong = true) == cumbia)
    assert(MusicSync.effectiveMode(MusicMode.Default, hasClipAudio = false, hasSong = true) == cumbia)
    assert(MusicSync.shouldMuteBuiltInBand(cumbia, musicMuted = false))

    val clock = BeatClock.start(Tempo.Default, 0.0)
    val d = SoundState.Default
    assert(ClickTrack.clicksBetween(clock, 0.0, 4.0).nonEmpty)
    assert(CountVoiceSchedule.eventsBetween(clock, 0.0, 4.0, d.voice).isEmpty)
    assert(CountVoiceSchedule.eventsBetween(clock, 0.0, 4.0, d.voice.toggleMaster).nonEmpty)
  }

  test("saved sound and music choices still override the defaults") {
    val saved = SoundState(
      mutes = SoundMutes(musicMuted = true, metronomeMuted = true),
      voice = CountVoice.Default.toggleMaster
    )
    assert(SoundState.restore(Some(SoundState.encode(saved))) == saved)
    assert(MusicMode.parse("video") == MusicMode.OriginalVideo)
    assert(MusicMode.parse("rhythm") == MusicMode.BuiltInRhythm)
    assert(MusicMode.parse("song:hot-salsa") == MusicMode.Song("hot-salsa"))
  }

  test("fresh playback starts at 140 BPM for every viewer mode; saved tempo is kept") {
    assert(Tempo.Default == 140.0)
    assert(UiState().bpm == 140.0)
    assert(CaptureSettings.EntryBpm == 140.0)
    assert(PlaybackState.Default.bpm == 140.0)
    assert(PlaybackState.startup(None).bpm == 140.0)
    assert(PlaybackState.startup(Some("broken")).bpm == 140.0)
    assert(Transport.BpmPresets.contains(Tempo.Default))
    for b <- List(120.0, 138.0, 180.0) do
      val saved = PlaybackState.encode(PlaybackState.Default.copy(bpm = b))
      assert(PlaybackState.startup(Some(saved)).bpm == b)
  }
