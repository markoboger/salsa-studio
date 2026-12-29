package salsa.web

import org.scalajs.dom
import org.scalajs.dom.{document, html}
import salsa.engine.music.*
import scala.scalajs.js

/** The narrow instrument strip on the right edge: one toggle button per instrument. Click: on/off (after the
  * double-click window); double click: solo / leave solo / move the solo (ClickGesture, Mixer). It brings its own
  * CSS (InstrumentStrip.Css), so the shared style.css is not touched.
  */
final class InstrumentStrip(player: InstrumentPlayer):
  private var gesture = ClickGesture.State()

  val element: html.Div = document.createElement("div").asInstanceOf[html.Div]
  element.className = "instrument-strip"
  element.setAttribute("role", "group")
  element.setAttribute("aria-label", "Instruments")

  private val list = document.createElement("div").asInstanceOf[html.Div]
  list.className = "instrument-list"
  private val title = document.createElement("div").asInstanceOf[html.Div]
  title.className = "strip-title"
  title.textContent = "Band"
  list.appendChild(title)

  private val buttons: Vector[(Instrument, html.Button)] = Instrument.values.toVector.map { i =>
    val b = document.createElement("button").asInstanceOf[html.Button]
    b.setAttribute("type", "button")
    b.setAttribute("data-instrument", i.toString)
    b.textContent = i.label
    b.title = s"${i.label}: click = on/off, double-click = solo"
    b.onclick = (_: dom.MouseEvent) => click(i)
    list.appendChild(b)
    i -> b
  }
  element.appendChild(list)

  // The two master switches, visually separated below the eight instruments.
  private val mutesBox = document.createElement("div").asInstanceOf[html.Div]
  mutesBox.className = "mute-list"
  private def muteButton(key: String, label: String, tip: String, action: SoundMutes => SoundMutes): html.Button =
    val b = document.createElement("button").asInstanceOf[html.Button]
    b.setAttribute("type", "button")
    b.setAttribute("data-mute", key)
    b.textContent = label
    b.title = tip
    b.onclick = (_: dom.MouseEvent) => player.setMutes(action(player.soundMutes))
    mutesBox.appendChild(b)
    b
  private val musicMuteButton = muteButton("music", "Music", "Mute / unmute all instruments", _.toggleMusic)
  private val metroMuteButton = muteButton("metronome", "Metronome", "Mute / unmute the metronome (click track)", _.toggleMetronome)
  element.appendChild(mutesBox)

  // Count voice: master toggle (styled like the mutes) and the counts 1-8 in a compact 4x2 grid.
  private val voiceBox = document.createElement("div").asInstanceOf[html.Div]
  voiceBox.className = "voice-list"
  private val voiceMaster = document.createElement("button").asInstanceOf[html.Button]
  voiceMaster.setAttribute("type", "button")
  voiceMaster.setAttribute("data-voice", "master")
  voiceMaster.textContent = "Count"
  voiceMaster.title = "Count voice on / off"
  voiceMaster.onclick = (_: dom.MouseEvent) => player.countVoice.setVoice(player.countVoice.state.toggleMaster)
  voiceBox.appendChild(voiceMaster)
  private val voiceGrid = document.createElement("div").asInstanceOf[html.Div]
  voiceGrid.className = "voice-grid"
  private val voiceButtons: Vector[(Int, html.Button)] = (1 to 8).toVector.map { n =>
    val b = document.createElement("button").asInstanceOf[html.Button]
    b.setAttribute("type", "button")
    b.setAttribute("data-count-voice", n.toString)
    b.textContent = n.toString
    b.title = s"Speak count ${n} (${CountVoice.word(n)})"
    b.onclick = (_: dom.MouseEvent) => player.countVoice.setVoice(player.countVoice.state.toggleCount(n))
    voiceGrid.appendChild(b)
    n -> b
  }
  voiceBox.appendChild(voiceGrid)
  // Language switch of the count voice: one small button per CountLanguage (DE | ES); switching takes effect with the
  // next word, the transport and the beat are not touched.
  private val langRow = document.createElement("div").asInstanceOf[html.Div]
  langRow.className = "voice-lang"
  langRow.setAttribute("role", "group")
  langRow.setAttribute("aria-label", "Count voice language")
  private val langButtons: Vector[(CountLanguage, html.Button)] = CountLanguage.values.toVector.map { l =>
    val b = document.createElement("button").asInstanceOf[html.Button]
    b.setAttribute("type", "button")
    b.setAttribute("data-voice-language", l.code)
    b.textContent = l.label
    b.title = "Count voice language: " + l.toString + " (" + l.word(1) + ", " + l.word(2) + ", " + l.word(3) + " ...)"
    b.onclick = (_: dom.MouseEvent) => player.countVoice.setLanguage(l)
    langRow.appendChild(b)
    l -> b
  }
  voiceBox.appendChild(langRow)
  element.appendChild(voiceBox)

  InstrumentStrip.injectCss()
  player.onChange(_ => render())
  player.onMutesChange(_ => render())
  player.countVoice.onChange(_ => render())
  render()

  private def run(actions: Vector[ClickGesture.Action]): Unit =
    if actions.nonEmpty then player.setMixer(ClickGesture.applyTo(player.mixer, actions))

  private def click(i: Instrument): Unit =
    val (s, actions) = gesture.click(i, dom.window.performance.now())
    gesture = s
    run(actions)
    if s.pending.isDefined then
      dom.window.setTimeout(() => {
        val (s2, a2) = gesture.tick(dom.window.performance.now())
        gesture = s2
        run(a2)
      }, ClickGesture.WindowMs + 15)

  private def render(): Unit =
    val m = player.mixer
    element.classList.toggle("solo-active", m.solo.isDefined)
    buttons.foreach { (i, b) =>
      val cls = Seq("instrument", if m.isOn(i) then "on" else "off") ++
        (if m.isSoloed(i) then Seq("soloed") else Nil) ++ (if m.isDimmed(i) then Seq("dimmed") else Nil)
      b.className = cls.mkString(" ")
      b.setAttribute("aria-pressed", m.isOn(i).toString)
      b.setAttribute("data-soloed", m.isSoloed(i).toString)
    }
    val mu = player.soundMutes
    def style(b: html.Button, muted: Boolean): Unit =
      b.className = if muted then "instrument mute muted" else "instrument mute on"
      b.setAttribute("aria-pressed", muted.toString)
    style(musicMuteButton, mu.musicMuted)
    style(metroMuteButton, mu.metronomeMuted)
    val cv = player.countVoice.state
    voiceMaster.className = if cv.masterOn then "instrument mute on" else "instrument mute muted"
    voiceMaster.setAttribute("aria-pressed", cv.masterOn.toString)
    voiceButtons.foreach { (n, b) =>
      val on = cv.isEnabled(n)
      b.className = (if on then "count-toggle on" else "count-toggle off") + (if cv.masterOn then "" else " voice-off")
      b.setAttribute("aria-pressed", on.toString)
    }
    langButtons.foreach { (l, b) =>
      val active = cv.language == l
      b.className = (if active then "lang-toggle on" else "lang-toggle off") + (if cv.masterOn then "" else " voice-off")
      b.setAttribute("aria-pressed", active.toString)
    }
    publish()

  /** Debug/test hook window.salsaStudioBand: mixer state and the live gain node values. Call it each frame. */
  def publish(): Unit =
    val m = player.mixer
    val m2 = player.soundMutes
    def obj(f: Instrument => js.Any): js.Dictionary[js.Any] =
      js.Dictionary(Instrument.values.toSeq.map(i => i.toString -> f(i))*)
    val gains = player.channelGains
    dom.window.asInstanceOf[js.Dynamic].salsaStudioBand = js.Dynamic.literal(
      solo = m.solo.fold("")(_.toString),
      on = obj(i => m.isOn(i)),
      targets = obj(i => m.targetGain(i)),
      gains = obj(i => gains.get(i).fold[js.Any](null)(g => g)),
      transport = player.transportGain.fold[js.Any](null)(g => g),
      musicMuted = m2.musicMuted, metronomeMuted = m2.metronomeMuted,
      master = player.masterGain.fold[js.Any](null)(g => g),
      metronome = player.metronomeGain.fold[js.Any](null)(g => g),
      samplesLoaded = player.loadedSamples,
      clicks = js.Array(player.scheduledClicks.toSeq*))
    val cv = player.countVoice.state
    dom.window.asInstanceOf[js.Dynamic].salsaStudioVoice = js.Dynamic.literal(
      masterOn = cv.masterOn,
      language = cv.language.code,
      enabled = js.Array((1 to 8).filter(cv.isEnabled)*),
      masterGain = player.countVoice.masterGain.fold[js.Any](null)(g => g),
      loaded = player.countVoice.loaded,
      scheduled = js.Array(player.countVoice.scheduled.toSeq*))

object InstrumentStrip:
  val StyleId: String = "instrument-strip-style"

  /** Right edge, below the big count, above the bottom transport bar; narrow so it covers little of the scene. */
  val Css: String =
    """.instrument-strip { position: fixed; right: 12px; top: 112px; bottom: 76px; width: 136px; display: flex; flex-direction: column; justify-content: center; pointer-events: none; z-index: 2; }
      |.instrument-strip .instrument-list { pointer-events: auto; display: flex; flex-direction: column; gap: 5px; max-height: 100%; overflow-y: auto; background: rgba(20, 24, 36, 0.82); padding: 8px 6px; border-radius: 10px; }
      |.instrument-strip .strip-title { font-size: 10px; letter-spacing: 0.08em; text-transform: uppercase; color: #9aa4c4; text-align: center; }
      |.instrument-strip button.instrument { display: flex; align-items: center; gap: 6px; width: 100%; padding: 5px 6px; font-size: 12px; text-align: left; user-select: none; transition: opacity 120ms, background 120ms; }
      |.instrument-strip button.instrument::before { content: ""; flex: none; width: 8px; height: 8px; border-radius: 50%; background: #4a5370; }
      |.instrument-strip button.instrument.on { background: #34405c; border-color: #f5c542; }
      |.instrument-strip button.instrument.on::before { background: #f5c542; box-shadow: 0 0 4px #f5c542; }
      |.instrument-strip button.instrument.off { color: #7d86a0; background: #232838; }
      |.instrument-strip button.instrument.soloed { background: #f5c542; color: #1d2230; font-weight: 700; border-color: #fff3c4; }
      |.instrument-strip button.instrument.soloed::before { background: #1d2230; box-shadow: none; }
      |.instrument-strip button.instrument.dimmed { opacity: 0.35; }
      |.instrument-strip .mute-list { pointer-events: auto; display: flex; flex-direction: column; gap: 5px; margin-top: 10px; background: rgba(20, 24, 36, 0.82); padding: 8px 6px; border-radius: 10px; }
      |.instrument-strip button.mute.muted { background: #6b2a33; border-color: #e2555f; color: #ffd9dc; text-decoration: line-through; }
      |.instrument-strip button.mute.muted::before { background: #e2555f; box-shadow: none; }
      |.instrument-strip .voice-list { pointer-events: auto; display: flex; flex-direction: column; gap: 5px; margin-top: 10px; background: rgba(20, 24, 36, 0.82); padding: 8px 6px; border-radius: 10px; }
      |.instrument-strip .voice-grid { display: grid; grid-template-columns: repeat(4, 1fr); gap: 4px; }
      |.instrument-strip button.count-toggle { padding: 3px 0; font-size: 12px; text-align: center; font-variant-numeric: tabular-nums; user-select: none; transition: opacity 120ms, background 120ms; }
      |.instrument-strip button.count-toggle.on { background: #34405c; border-color: #f5c542; color: #f5c542; font-weight: 600; }
      |.instrument-strip button.count-toggle.off { color: #7d86a0; background: #232838; }
      |.instrument-strip button.count-toggle.voice-off { opacity: 0.45; }
      |.instrument-strip .voice-lang { display: grid; grid-template-columns: 1fr 1fr; gap: 4px; }
      |.instrument-strip button.lang-toggle { padding: 3px 0; font-size: 11px; letter-spacing: 0.06em; text-align: center; user-select: none; transition: opacity 120ms, background 120ms; }
      |.instrument-strip button.lang-toggle.on { background: #34405c; border-color: #f5c542; color: #f5c542; font-weight: 700; }
      |.instrument-strip button.lang-toggle.off { color: #7d86a0; background: #232838; }
      |.instrument-strip button.lang-toggle.voice-off { opacity: 0.45; }
      |.instrument-strip .music-source-box { pointer-events: auto; display: flex; flex-direction: column; gap: 5px; margin-top: 8px; background: rgba(20, 24, 36, 0.88); padding: 8px 6px; border-radius: 10px; }
      |.instrument-strip .music-source-list { display: flex; flex-direction: column; gap: 3px; }
      |.instrument-strip .music-source-subtitle { font-size: 9px; letter-spacing: 0.04em; color: #9aa4c4; margin-top: 3px; padding-left: 2px; }
      |.instrument-strip button.music-source-item { display: flex; align-items: flex-start; gap: 6px; width: 100%; padding: 4px 6px; font-size: 11px; line-height: 1.25; text-align: left; color: #c9d1ea; background: #232838; border: 1px solid #3c4664; border-radius: 6px; cursor: pointer; user-select: none; }
      |.instrument-strip button.music-source-item::before { content: ""; flex: none; width: 8px; height: 8px; margin-top: 3px; border-radius: 50%; background: #4a5370; }
      |.instrument-strip button.music-source-item:hover { border-color: #f5c542; }
      |.instrument-strip button.music-source-item.on { background: #34405c; border-color: #f5c542; color: #fff; font-weight: 600; }
      |.instrument-strip button.music-source-item.on::before { background: #f5c542; box-shadow: 0 0 4px #f5c542; }
      |.instrument-strip .music-nudge-row { display: grid; grid-template-columns: repeat(5, 1fr); gap: 2px; align-items: center; }
      |.instrument-strip button.music-nudge-btn { padding: 3px 1px; font-size: 10px; text-align: center; background: #232838; color: #d0d7ee; border: 1px solid #3c4664; border-radius: 4px; cursor: pointer; }
      |.instrument-strip button.music-nudge-btn:hover { background: #34405c; border-color: #f5c542; color: #f5c542; }
      |.instrument-strip button.music-nudge-val { padding: 3px 1px; font-size: 9px; text-align: center; font-variant-numeric: tabular-nums; background: #1a1f2e; color: #f5c542; border: 1px solid #3c4664; border-radius: 4px; cursor: pointer; }
      |.instrument-strip .music-attrib { font-size: 9px; line-height: 1.25; color: #9aa4c4; word-break: break-word; }
      |.instrument-strip .music-attrib a { color: #9ec5ff; text-decoration: underline; }
      |""".stripMargin

  def injectCss(): Unit =
    if document.getElementById(StyleId) == null then
      val s = document.createElement("style")
      s.id = StyleId
      s.textContent = Css
      document.head.appendChild(s)
