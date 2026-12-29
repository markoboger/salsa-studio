package salsa.engine.music

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import salsa.engine.CaptureTake

class MusicSourceSpec extends AnyFunSuite with Matchers:

  test("MusicMode encodes and parses all variants safely"):
    MusicMode.parse(MusicMode.OriginalVideo.code) shouldBe MusicMode.OriginalVideo
    MusicMode.parse(MusicMode.BuiltInRhythm.code) shouldBe MusicMode.BuiltInRhythm
    MusicMode.parse(MusicMode.Song("no-frills-salsa").code) shouldBe MusicMode.Song("no-frills-salsa")
    MusicMode.parse("") shouldBe MusicMode.Default
    MusicMode.parse("song:") shouldBe MusicMode.Default
    MusicMode.parse("unknown") shouldBe MusicMode.Default

  test("SongCatalog decodes songs.json entries including unicode attribution"):
    val json =
      """{
        |  "version": 1,
        |  "songs": [
        |    {
        |      "id": "hot-salsa",
        |      "title": "Hot Salsa",
        |      "artist": "Jason Shaw (Audionautix)",
        |      "style": "Salsa",
        |      "license": "CC BY 3.0",
        |      "licenseUrl": "https://creativecommons.org/licenses/by/3.0/",
        |      "sourceUrl": "https://commons.wikimedia.org/wiki/File:Audionautix-com-ccby-hotsalsa.mp3",
        |      "attribution": "Hot Salsa \u2014 music by audionautix.com (Jason Shaw), CC BY 3.0",
        |      "audio": "music/hot-salsa.m4a",
        |      "bpm": 120.0,
        |      "firstBeatSec": 1.376,
        |      "durationSec": 140.579
        |    }
        |  ]
        |}""".stripMargin
    val songs = SongCatalog.decode(json)
    songs should have size 1
    songs.head.id shouldBe "hot-salsa"
    songs.head.bpm shouldBe 120.0
    songs.head.firstBeatSec shouldBe 1.376
    songs.head.attribution should include("\u2014")
    songs.head.license shouldBe "CC BY 3.0"

  test("ClipAudioManifest decodes clips and take keys"):
    val json =
      """{
        |  "version": 1,
        |  "clips": {
        |    "yt:salsaventura:01": {
        |      "audio": "mocap/video_audio/salsaventura/01_basic.m4a",
        |      "bpm": 145.0,
        |      "firstBeatSec": 0.42,
        |      "durationSec": 44.96,
        |      "downbeatConfidence": 0.4
        |    },
        |    "take:BasicStep": {
        |      "audio": "mocap/salsa_basic_gvhmr_audio.m4a",
        |      "bpm": 192.8,
        |      "firstBeatSec": 0.12,
        |      "durationSec": 11.3
        |    }
        |  }
        |}""".stripMargin
    val m = ClipAudioManifest.decode(json)
    m("yt:salsaventura:01").audio shouldBe "mocap/video_audio/salsaventura/01_basic.m4a"
    m("yt:salsaventura:01").bpm shouldBe 145.0
    m(ClipAudioManifest.takeKey(CaptureTake.BasicStep)).audio shouldBe "mocap/salsa_basic_gvhmr_audio.m4a"

  test("effectiveMode falls back to BuiltInRhythm when requested audio is missing"):
    MusicSync.effectiveMode(MusicMode.OriginalVideo, hasClipAudio = true, hasSong = false) shouldBe MusicMode.OriginalVideo
    MusicSync.effectiveMode(MusicMode.OriginalVideo, hasClipAudio = false, hasSong = true) shouldBe MusicMode.BuiltInRhythm
    MusicSync.effectiveMode(MusicMode.Song("hot-salsa"), hasClipAudio = true, hasSong = true) shouldBe MusicMode.Song("hot-salsa")
    MusicSync.effectiveMode(MusicMode.Song("missing"), hasClipAudio = true, hasSong = false) shouldBe MusicMode.BuiltInRhythm
    MusicSync.effectiveMode(MusicMode.BuiltInRhythm, hasClipAudio = true, hasSong = true) shouldBe MusicMode.BuiltInRhythm

  test("built-in band is muted whenever external audio plays or user mutes music"):
    MusicSync.shouldMuteBuiltInBand(MusicMode.OriginalVideo, musicMuted = false) shouldBe true
    MusicSync.shouldMuteBuiltInBand(MusicMode.Song("hot-salsa"), musicMuted = false) shouldBe true
    MusicSync.shouldMuteBuiltInBand(MusicMode.BuiltInRhythm, musicMuted = false) shouldBe false
    MusicSync.shouldMuteBuiltInBand(MusicMode.BuiltInRhythm, musicMuted = true) shouldBe true

  test("songPlaybackRate tempo-matches the song to the clip's live tempo"):
    MusicSync.songPlaybackRate(145.0, 145.0, 145.0, 120.0) shouldBe (145.0 / 120.0) +- 1e-9
    MusicSync.songPlaybackRate(72.5, 145.0, 145.0, 120.0) shouldBe (72.5 / 120.0) +- 1e-9
    MusicSync.songPlaybackRate(40.0, 145.0, 145.0, 160.0) shouldBe 0.5
    MusicSync.songPlaybackRate(300.0, 145.0, 145.0, 100.0) shouldBe 2.0

  test("songTargetTime aligns count 1 and beat grid and wraps on 8-beat phrase boundaries"):
    val t0 = MusicSync.songTargetTime(
      clipTime = 1.5, clipFirstBeatSec = 1.5, clipAudioBpm = 145.0,
      songFirstBeatSec = 2.1, songBpm = 120.0, songDurationSec = 120.0, nudgeMs = 0.0
    )
    t0 shouldBe 2.1 +- 1e-9
    val t8 = MusicSync.songTargetTime(
      clipTime = 1.5 + 8.0 * 60.0 / 145.0, clipFirstBeatSec = 1.5, clipAudioBpm = 145.0,
      songFirstBeatSec = 2.1, songBpm = 120.0, songDurationSec = 120.0, nudgeMs = 0.0
    )
    t8 shouldBe (2.1 + 4.0) +- 1e-9
    val nudge1Beat = MusicSync.beatNudgeMs(145.0, 1.0)
    val tNudged = MusicSync.songTargetTime(
      clipTime = 1.5, clipFirstBeatSec = 1.5, clipAudioBpm = 145.0,
      songFirstBeatSec = 2.1, songBpm = 120.0, songDurationSec = 120.0, nudgeMs = nudge1Beat
    )
    tNudged shouldBe (2.1 + 0.5) +- 0.01


  test("SongCatalog decodes mid-song grooveStartSec and grooveEndSec"):
    val json =
      """{
        |  "songs": [
        |    {
        |      "id": "hot-salsa",
        |      "audio": "music/hot-salsa.m4a",
        |      "bpm": 120.0,
        |      "firstBeatSec": 47.3749,
        |      "grooveStartSec": 47.3749,
        |      "grooveEndSec": 139.3749,
        |      "durationSec": 140.579
        |    },
        |    {
        |      "id": "legacy",
        |      "audio": "music/legacy.m4a",
        |      "bpm": 120.0,
        |      "firstBeatSec": 1.376,
        |      "durationSec": 140.579
        |    }
        |  ]
        |}""".stripMargin
    val songs = SongCatalog.decode(json)
    songs should have size 2
    songs(0).grooveStart shouldBe 47.3749 +- 1e-9
    songs(0).grooveEnd shouldBe 139.3749 +- 1e-9
    songs(0).grooveStart should be > 10.0
    songs(1).grooveStart shouldBe 1.376 +- 1e-9
    songs(1).grooveEnd shouldBe 140.579 +- 1e-9

  test("captured clips: song Count 1 starts at the mid-song groove on the app's Takt count 1"):
    // PromptHMR binding: firstCountAt 0, Takt 132 BPM. Clip time 0 is Takt beat 0 = Count 1.
    MusicSync.songTargetTimeOnTakt(0.0, 0.0, 132.0, 47.3749, 139.3749, 120.0, 140.579, 0.0) shouldBe 47.3749 +- 1e-9
    // 8 Takt beats later the song is 8 song beats later (8 * 60/120 = 4 s), whatever the song tempo.
    val t8 = MusicSync.songTargetTimeOnTakt(8.0 * 60.0 / 132.0, 0.0, 132.0, 47.3749, 139.3749, 120.0, 140.579, 0.0)
    t8 shouldBe (47.3749 + 4.0) +- 1e-9
    // Library of Dance binding with count 1 at 1.161 s: that clip time is Takt beat 0.
    MusicSync.songTargetTimeOnTakt(1.161, 1.161, 192.86, 39.7741, 162.2569, 145.0, 167.236, 0.0) shouldBe 39.7741 +- 1e-9

  test("song playback rate follows the app Takt tempo, not the detected clip audio tempo"):
    // playback 120 BPM on a Takt of 132 BPM: rate 120/120 = 1 for a 120 BPM song, even if clip audio was 145 BPM
    MusicSync.songPlaybackRate(120.0, 132.0, 145.0, 120.0) shouldBe 1.0 +- 1e-9
    MusicSync.songPlaybackRate(132.0, 132.0, 145.0, 120.0) shouldBe (132.0 / 120.0) +- 1e-9

  test("song wraps on whole 8-beat phrases inside the groove and never returns to the intro"):
    val gs = 47.3749
    val ge = 139.3749
    val phrases = 23
    val cycleBeats = phrases * 8.0
    // exactly one groove cycle later (cycleBeats Takt beats) the song is back at grooveStart
    val taktBpm = 132.0
    val tWrap = MusicSync.songTargetTimeOnTakt(cycleBeats * 60.0 / taktBpm, 0.0, taktBpm, gs, ge, 120.0, 140.579, 0.0)
    tWrap shouldBe gs +- 1e-6
    // just before the wrap the song is still before grooveEnd
    val tBefore = MusicSync.songTargetTimeOnTakt((cycleBeats - 0.01) * 60.0 / taktBpm, 0.0, taktBpm, gs, ge, 120.0, 140.579, 0.0)
    tBefore should be < ge
    tBefore should be >= ge - 0.01 * 60.0 / 120.0 - 1e-6
    // sweeping many Takt beats, including negative lead-in beats, never lands before grooveStart or at/after grooveEnd
    for k <- -40 to 2000 do
      val t = MusicSync.songTargetTimeOnTakt(k * 0.37 * 60.0 / taktBpm, 0.0, taktBpm, gs, ge, 120.0, 140.579, 0.0)
      withClue(s"beat sample $k -> $t: ") {
        t should be >= gs - 1e-9
        t should be < ge + 1e-9
      }

  test("DSL figures: beat 0 maps to the groove start and wraps inside the groove"):
    MusicSync.songTargetTimeOnBeats(0.0, 39.7741, 145.0, 167.236, 0.0, 162.2569, 138.0) shouldBe 39.7741 +- 1e-9
    MusicSync.songTargetTimeOnBeats(37.0 * 8.0, 39.7741, 145.0, 167.236, 0.0, 162.2569, 138.0) shouldBe 39.7741 +- 1e-6
    val t = MusicSync.songTargetTimeOnBeats(-3.0, 39.7741, 145.0, 167.236, 0.0, 162.2569, 138.0)
    t should be >= 39.7741
    t should be < 162.2569
    // +1 Takt beat nudge at 138 BPM shifts the song by one song beat
    val n = MusicSync.beatNudgeMs(138.0, 1.0)
    MusicSync.songTargetTimeOnBeats(0.0, 39.7741, 145.0, 167.236, n, 162.2569, 138.0) shouldBe (39.7741 + 60.0 / 145.0) +- 2e-3

  test("videoTargetTime aligns audio 0 to GLB frame 0 and applies nudge"):
    MusicSync.videoTargetTime(0.0, 0.0, 30.0) shouldBe 0.0
    MusicSync.videoTargetTime(5.2, 100.0, 30.0) shouldBe 5.3 +- 1e-9
    MusicSync.videoTargetTime(0.05, -200.0, 30.0) shouldBe 0.0
    MusicSync.videoTargetTime(35.0, 0.0, 30.0) shouldBe 29.98 +- 1e-9
