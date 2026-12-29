package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.engine.CaptureTake
import salsa.engine.music.*
import scala.scalajs.js
import scala.scalajs.js.Dynamic.literal

/** Dedicated HTMLAudio player for original clip video audio (all 283 PromptHMR clips + 6 Library of Dance takes)
  * and tempo-matched, beat-aligned openly licensed salsa songs. Preserves pitch across playback-speed changes and
  * stays locked to the animation clock across play, pause, seek, loop, and manual sync nudges.
  */
final class ClipMusicPlayer:
  private val audio: html.Audio = dom.document.createElement("audio").asInstanceOf[html.Audio]
  audio.preload = "auto"
  audio.loop = false
  audio.asInstanceOf[js.Dynamic].preservesPitch = true
  audio.asInstanceOf[js.Dynamic].webkitPreservesPitch = true

  private var songs: Vector[SongEntry] = Vector.empty
  private var clipAudio: Map[String, ClipAudioEntry] = Map.empty
  private var requestedMode: MusicMode = MusicMode.Default
  private var nudgeMs: Double = 0.0
  private var activeSrc: String = ""
  private var audioError: String = ""
  private var playError: String = ""
  private var playRequested: Boolean = false
  private var resyncs: Int = 0
  private var lastEffective: MusicMode = MusicMode.BuiltInRhythm
  private var lastTargetSec: Double = 0.0
  private var lastRate: Double = 1.0
  private var lastClipBpm: Double = 145.0
  private var lastSongBpm: Double = 0.0
  private var lastClipKey: String = ""
  private var lastMuted: Boolean = false
  private var lastGrooveStart: Double = 0.0
  private var lastGrooveEnd: Double = 0.0
  private var lastTaktBeat: Double = 0.0

  audio.addEventListener("error", (_: dom.Event) =>
    audioError = Option(audio.error).fold("audio error")(e => "audio error " + e.code)
  )

  def setSongs(list: Vector[SongEntry]): Unit = songs = list
  def songList: Vector[SongEntry] = songs
  def setClipAudio(entries: Map[String, ClipAudioEntry]): Unit = clipAudio = entries
  def clipAudioCount: Int = clipAudio.size

  def mode: MusicMode = requestedMode
  def setMode(m: MusicMode): Unit =
    if m != requestedMode then
      requestedMode = m
      if m == MusicMode.BuiltInRhythm then pause()

  def currentNudgeMs: Double = nudgeMs
  def setNudgeMs(ms: Double): Unit = nudgeMs = MusicSync.clampNudgeMs(ms)
  def addNudgeMs(delta: Double): Unit = setNudgeMs(nudgeMs + delta)
  def resetNudge(): Unit = nudgeMs = 0.0

  def activeClipBpm: Double = lastClipBpm
  def effectiveMode: MusicMode = lastEffective
  def selectedSong: Option[SongEntry] = requestedMode match
    case MusicMode.Song(id) => songs.find(_.id == id)
    case _                  => None

  def clipEntryFor(youtubeClipId: Option[String], captureActive: Boolean, take: CaptureTake): Option[ClipAudioEntry] =
    youtubeClipId match
      case Some(id) => clipAudio.get(id)
      case None if captureActive =>
        clipAudio.get(ClipAudioManifest.takeKey(take)).orElse(
          Some(ClipAudioEntry(VideoWallStage.audioOf(take), 192.8, 0.0, 0.0, 0.0))
        )
      case None => None

  def hasClipAudioFor(youtubeClipId: Option[String], captureActive: Boolean, take: CaptureTake): Boolean =
    clipEntryFor(youtubeClipId, captureActive, take).isDefined

  def resolveEffectiveMode(youtubeClipId: Option[String], captureActive: Boolean, take: CaptureTake): MusicMode =
    val hasClip = hasClipAudioFor(youtubeClipId, captureActive, take)
    val hasSong = selectedSong.isDefined
    MusicSync.effectiveMode(requestedMode, hasClip, hasSong)

  private def setSource(url: String): Unit =
    if url != activeSrc then
      pause()
      activeSrc = url
      audioError = ""
      playError = ""
      if url.nonEmpty then
        audio.src = url
        audio.load()

  def pause(): Unit =
    if !audio.paused then audio.pause()

  /** Syncs playback for a captured clip (YouTube/PromptHMR or Library of Dance take).
    * Returns the resolved effective MusicMode so the caller can mute/unmute the built-in rhythm band.
    */
  def updateCapture(
      youtubeClipId: Option[String],
      take: CaptureTake,
      clipTime: Double,
      running: Boolean,
      playbackBpm: Double,
      bindingSourceBpm: Double,
      bindingFirstCountAt: Double,
      musicMuted: Boolean,
      silentMode: Boolean
  ): MusicMode =
    val clipKey = youtubeClipId.getOrElse(ClipAudioManifest.takeKey(take))
    if clipKey != lastClipKey then lastClipKey = clipKey
    val entry   = clipEntryFor(youtubeClipId, captureActive = true, take)
    val songOpt = selectedSong
    val eff     = MusicSync.effectiveMode(requestedMode, entry.isDefined, songOpt.isDefined)
    lastEffective = eff
    // The song follows the app's Takt (the binding count grid that drives metronome and count voice), not the
    // detected tempo of the clip's own audio, which can differ from the Takt.
    lastClipBpm = if bindingSourceBpm > 0.0 then bindingSourceBpm else entry.map(_.bpm).getOrElse(145.0)
    val muted = musicMuted || silentMode
    lastMuted = muted
    eff match
      case MusicMode.BuiltInRhythm =>
        pause()
        lastSongBpm = 0.0
      case MusicMode.OriginalVideo =>
        entry.foreach { e =>
          lastSongBpm = 0.0
          setSource(e.audio)
          val rate   = MusicSync.videoPlaybackRate(playbackBpm, bindingSourceBpm)
          val target = MusicSync.videoTargetTime(clipTime, nudgeMs, e.durationSec)
          driveAudio(running, muted, rate, target)
        }
      case MusicMode.Song(_) =>
        songOpt.foreach { s =>
          lastSongBpm = s.bpm
          setSource(s.audio)
          lastGrooveStart = s.grooveStart
          lastGrooveEnd = s.grooveEnd
          lastTaktBeat = MusicSync.taktBeatAtClipTime(clipTime, bindingFirstCountAt, bindingSourceBpm)
          val rate   = MusicSync.songPlaybackRate(playbackBpm, bindingSourceBpm, bindingSourceBpm, s.bpm)
          val target = MusicSync.songTargetTimeOnTakt(
            clipTime, bindingFirstCountAt, bindingSourceBpm, s.grooveStart, s.grooveEnd, s.bpm, s.durationSec, nudgeMs
          )
          driveAudio(running, muted, rate, target)
        }
    eff

  /** Syncs playback when a procedural DSL figure is active (OriginalVideo falls back to BuiltInRhythm; open Songs play on the beat clock). */
  def updateDsl(
      beat: Double,
      running: Boolean,
      playbackBpm: Double,
      musicMuted: Boolean,
      silentMode: Boolean
  ): MusicMode =
    val songOpt = selectedSong
    val eff     = MusicSync.effectiveMode(requestedMode, hasClipAudio = false, hasSong = songOpt.isDefined)
    lastEffective = eff
    lastClipBpm = playbackBpm
    val muted = musicMuted || silentMode
    lastMuted = muted
    eff match
      case MusicMode.Song(_) =>
        songOpt.foreach { s =>
          lastSongBpm = s.bpm
          setSource(s.audio)
          val rate   = MusicSync.clampRate(playbackBpm / s.bpm)
          lastGrooveStart = s.grooveStart
          lastGrooveEnd = s.grooveEnd
          lastTaktBeat = beat
          val target = MusicSync.songTargetTimeOnBeats(beat, s.grooveStart, s.bpm, s.durationSec, nudgeMs, s.grooveEnd, playbackBpm)
          driveAudio(running, muted, rate, target)
        }
      case _ =>
        pause()
        lastSongBpm = 0.0
    eff

  private def driveAudio(running: Boolean, muted: Boolean, rate: Double, target: Double): Unit =
    lastRate = rate
    lastTargetSec = target
    audio.muted = muted
    val ready = audio.readyState.asInstanceOf[Int]
    if !running || audioError.nonEmpty then
      pause()
      if ready >= 1 && MusicSync.needsResync(audio.currentTime, target) && !audio.seeking then
        audio.currentTime = target
    else if ready >= 1 then
      if math.abs(audio.playbackRate - rate) > 1e-4 then audio.playbackRate = rate
      if MusicSync.needsResync(audio.currentTime, target) && !audio.seeking then
        audio.currentTime = target
        resyncs += 1
      if audio.paused && !playRequested then
        playRequested = true
        audio.play().asInstanceOf[js.Promise[Unit]].toFuture
          .recover { case e => playError = "" + e }(scala.concurrent.ExecutionContext.global)
          .onComplete(_ => playRequested = false)(scala.concurrent.ExecutionContext.global)

  def status: js.Dynamic =
    val driftMs = if activeSrc.nonEmpty then math.round((audio.currentTime - lastTargetSec) * 1000.0).toDouble else 0.0
    literal(
      mode = requestedMode.code,
      effectiveMode = lastEffective.code,
      clipKey = lastClipKey,
      activeSrc = activeSrc,
      currentSrc = audio.currentSrc,
      songTitle = selectedSong.map(_.title).getOrElse(""),
      songArtist = selectedSong.map(_.artist).getOrElse(""),
      songLicense = selectedSong.map(_.license).getOrElse(""),
      clipBpm = lastClipBpm,
      songBpm = lastSongBpm,
      playbackRate = lastRate,
      targetSec = lastTargetSec,
      currentSec = audio.currentTime,
      driftMs = driftMs,
      nudgeMs = nudgeMs,
      paused = audio.paused,
      muted = lastMuted,
      readyState = audio.readyState.asInstanceOf[Int],
      resyncs = resyncs,
      grooveStartSec = lastGrooveStart,
      grooveEndSec = lastGrooveEnd,
      taktBeat = lastTaktBeat,
      songsLoaded = songs.size,
      clipAudioLoaded = clipAudio.size,
      error = audioError,
      playError = playError
    )
