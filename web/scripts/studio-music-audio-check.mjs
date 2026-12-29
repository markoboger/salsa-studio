import { launchMutedChrome } from "./headless.mjs";

const viewer = process.argv[2] || "http://127.0.0.1:5178/";
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const failures = [];
const check = (ok, what) => { console.log((ok ? "ok   " : "FAIL ") + what); if (!ok) failures.push(what); };

const chrome = await launchMutedChrome({ port: 9378, width: 1440, height: 900 });
const errors = [];
chrome.onEvent((e) => {
  if (e.method === "Runtime.exceptionThrown") errors.push(e.params.exceptionDetails?.exception?.description || e.params.exceptionDetails?.text);
  if (e.method === "Runtime.consoleAPICalled" && (e.params.type === "error" || e.params.type === "assert"))
    errors.push(e.params.args.map((a) => a.value ?? a.description).join(" "));
  if (e.method === "Log.entryAdded" && e.params.entry.level === "error") errors.push(e.params.entry.text + " " + (e.params.entry.url || ""));
});

const ev = (expr) => chrome.evaluate(expr);
const json = (expr) => ev("JSON.stringify(" + expr + ")").then(JSON.parse);

try {
  await chrome.send("Log.enable");
  const url = viewer + (viewer.includes("?") ? "&" : "?") + "silent=1";
  await chrome.send("Page.navigate", { url });
  await sleep(1500);
  for (let i = 0; i < 80; i++) {
    const m = await json("window.salsaStudioCapture ? window.salsaStudioCapture.status().music : null").catch(() => null);
    if (m && m.songsLoaded >= 6 && m.clipAudioLoaded >= 280) break;
    await sleep(250);
  }
  const initSt = await json("window.salsaStudioCapture.status().music");
  check(initSt.songsLoaded === 6, "loaded 6 open salsa songs (got " + initSt.songsLoaded + ")");
  check(initSt.clipAudioLoaded === 289, "loaded 289 clip audio entries (got " + initSt.clipAudioLoaded + ")");
  check(initSt.mode === "song:no-frills-cumbia", "default music mode is No Frills Cumbia (got " + initSt.mode + ")");
  const initAll = await json("window.salsaStudioCapture.status()");
  check(initAll.bpm === 140, "default tempo is 140 BPM (got " + initAll.bpm + ")");
  const initSound = await json("({musicMuted: window.salsaStudioBand?.musicMuted, metronomeMuted: window.salsaStudioBand?.metronomeMuted, countOn: window.salsaStudioVoice?.masterOn})") || {};
  check(initSound.musicMuted === false, "Music is on by default");
  check(initSound.metronomeMuted === false, "Metronome is on by default");
  check(initSound.countOn === false, "Spoken counts are off by default");

  const optCount = await ev("document.querySelectorAll('#sound-music-source button.music-source-item').length");
  check(optCount === 8, "Audio source list has 8 one-click buttons: video + rhythm + 6 songs (got " + optCount + ")");
  const selCount = await ev("document.querySelectorAll('select#sound-music-source, select.music-source-select').length");
  check(selCount === 0, "Audio sources are direct buttons, not a dropdown (selects found: " + selCount + ")");
  const onSrc = await ev("Array.from(document.querySelectorAll('#sound-music-source button.music-source-item.on')).map(b => b.getAttribute('data-music-source')).join(',')");
  check(onSrc === "song:no-frills-cumbia", "Exactly the No Frills Cumbia button is highlighted by default (got '" + onSrc + "')");
  const defaultLabel = await ev("document.querySelector('#sound-music-source button.music-source-item.on')?.getAttribute('aria-checked') + ':' + document.querySelector('#sound-music-source button.music-source-item.on')?.textContent");
  check(defaultLabel.startsWith("true:No Frills Cumbia"), "Default button is selected and labelled No Frills Cumbia (got '" + defaultLabel + "')");

  const selectClip = async (clipId) => {
    await ev("(() => { const s = document.getElementById('capture-figure'); s.value = " + JSON.stringify(clipId) + "; s.dispatchEvent(new Event('change', { bubbles: true })); })()");
    await sleep(1200);
  };

  // Clip 1: Salsaventura 01
  await selectClip("yt:salsaventura:01");
  // Click Play button in transport bar (first button in .transport or #play)
  const playLabel = await ev("(() => { const b = document.querySelector('.transport button, #play, button[aria-label*=Play], button[title*=Play]'); if (!b) return 'NONE'; b.click(); return b.id + ':' + b.className + ':' + b.textContent; })()");
  console.log("info clicked play button:", playLabel);
  await sleep(2000);
  const defaults = await json("window.salsaStudioCapture.status()");
  check(defaults.music.effectiveMode === "song:no-frills-cumbia", "Default playback uses No Frills Cumbia (got " + defaults.music.effectiveMode + ")");
  check(defaults.music.activeSrc === "music/no-frills-cumbia.m4a", "Default playback loads music/no-frills-cumbia.m4a (" + defaults.music.activeSrc + ")");
  check(defaults.music.readyState >= 1 && defaults.music.error === "" && !defaults.music.paused, "Default song is playing cleanly");
  const cumbiaRate = Math.max(0.5, Math.min(2.0, defaults.bpm / defaults.music.songBpm));
  check(Math.abs(defaults.music.playbackRate - cumbiaRate) < 0.01, "Default song is tempo-matched to playback speed");

  // The remaining clip checks explicitly select the original video audio.
  await ev("Array.from(document.querySelectorAll('#sound-music-source button.music-source-item')).find(b => b.getAttribute('data-music-source') === 'video').click()");
  await sleep(1500);
  const c1 = await json("window.salsaStudioCapture.status()");
  check(c1.music.effectiveMode === "video", "Clip 1 effectiveMode is video (got " + c1.music.effectiveMode + ")");
  check(c1.music.activeSrc.includes("mocap/video_audio/salsaventura/01_"), "Clip 1 plays its own audio (" + c1.music.activeSrc + ")");
  check(c1.music.readyState >= 1 && c1.music.error === "", "Clip 1 audio loaded cleanly (readyState=" + c1.music.readyState + ", err=" + c1.music.error + ")");
  check(!c1.music.paused && c1.music.currentSec > 0.2 && Math.abs(c1.music.driftMs) < 120, "Clip 1 audio playing in sync (paused=" + c1.music.paused + ", t=" + c1.music.currentSec.toFixed(2) + "s, driftMs=" + c1.music.driftMs + ")");

  // Clip 2: Salsaventura 17 (Intermediate with 8.5s montage offset)
  await selectClip("yt:salsaventura:17");
  let c2 = null;
  for (let i = 0; i < 30; i++) {
    await sleep(250);
    c2 = await json("window.salsaStudioCapture.status()");
    if (c2.music.activeSrc.includes("17_") && c2.music.readyState >= 2 && !c2.music.paused && c2.music.currentSec > 0.2) break;
  }
  check(c2.music.activeSrc.includes("mocap/video_audio/salsaventura/17_"), "Clip 2 plays its own audio (" + c2.music.activeSrc + ")");
  check(c2.music.activeSrc !== c1.music.activeSrc, "Clip 1 and Clip 2 play DIFFERENT original audio files");
  check(c2.music.readyState >= 1 && c2.music.error === "", "Clip 2 audio loaded cleanly (readyState=" + c2.music.readyState + ")");
  check(!c2.music.paused && c2.music.currentSec > 0.2 && Math.abs(c2.music.driftMs) < 120, "Clip 2 audio playing in sync (paused=" + c2.music.paused + ", t=" + c2.music.currentSec.toFixed(2) + "s, driftMs=" + c2.music.driftMs + ")");

  // Open Salsa Song: Hot Salsa (120 BPM) tempo-matched to Clip 2 live speed
  await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"song:hot-salsa\"]'); if (b) b.click(); return !!b; })()");
  await sleep(2200);
  const s1 = await json("window.salsaStudioCapture.status()");
  // Song rate follows the app Takt: one song beat per Takt beat at the playback tempo.
  const expectedRate = Math.max(0.5, Math.min(2.0, s1.bpm / s1.music.songBpm));
  const songsManifest = (await fetch(new URL('music/songs.json', viewer)).then(r => r.json()));
  const hot = songsManifest.songs.find(x => x.id === 'hot-salsa');
  const attribText = await ev("document.getElementById('sound-music-attribution')?.textContent || ''");
  const attribHref = await ev("document.querySelector('#sound-music-attribution a')?.href || ''");
  check(s1.music.effectiveMode === "song:hot-salsa", "Song mode active (" + s1.music.effectiveMode + ")");
  check(s1.music.activeSrc === "music/hot-salsa.m4a", "Song src is music/hot-salsa.m4a (" + s1.music.activeSrc + ")");
  check(Math.abs(s1.music.playbackRate - expectedRate) < 0.01, "Hot Salsa (120 BPM) tempo-matched to live clip speed (rate=" + s1.music.playbackRate.toFixed(3) + "x, expected=" + expectedRate.toFixed(3) + "x)");
  check(!s1.music.paused && s1.music.error === "" && Math.abs(s1.music.driftMs) < 120, "Hot Salsa playing in sync (paused=" + s1.music.paused + ", t=" + s1.music.currentSec.toFixed(2) + "s, driftMs=" + s1.music.driftMs + ")");
  check(attribText.includes("Hot Salsa") && attribText.includes("CC BY 3.0") && attribHref.includes("wikimedia.org"), "Attribution displayed with license & source URL (" + attribText + ")");
  check(hot.grooveStartSec > 10 && s1.music.grooveStartSec === hot.grooveStartSec, "Hot Salsa groove starts mid-song (grooveStartSec=" + hot.grooveStartSec + "s)");
  check(s1.music.currentSec >= hot.grooveStartSec - 0.1 && s1.music.currentSec < hot.grooveEndSec, "Hot Salsa plays inside its groove [" + hot.grooveStartSec + ", " + hot.grooveEndSec + "] (t=" + s1.music.currentSec.toFixed(2) + "s)");
  const songBeatPos = (s1.music.currentSec - hot.grooveStartSec) / (60 / s1.music.songBpm);
  let beatDiff = ((songBeatPos - s1.music.taktBeat) % 1 + 1) % 1; if (beatDiff > 0.5) beatDiff -= 1;
  const beatErrMs = Math.abs(beatDiff) * (60 / s1.music.songBpm) / s1.music.playbackRate * 1000;
  check(Math.abs(s1.music.driftMs) < 80 && beatErrMs < 80, "Hot Salsa beat grid locked to app Takt (taktBeat=" + s1.music.taktBeat.toFixed(3) + ", songBeat=" + songBeatPos.toFixed(3) + ", beatErr=" + beatErrMs.toFixed(0) + " ms, driftMs=" + s1.music.driftMs + ")");

  // Every song: selecting it starts inside its own mid-song groove and stays locked.
  for (const song of songsManifest.songs) {
    await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"song:" + song.id + "\"]'); if (b) b.click(); return !!b; })()");
    let m = null;
    for (let i = 0; i < 30; i++) {
      await sleep(250);
      m = (await json("window.salsaStudioCapture.status()")).music;
      if (m.activeSrc === song.audio && m.readyState >= 2 && !m.paused && Math.abs(m.driftMs) < 80) break;
    }
    const st = await json("window.salsaStudioCapture.status()");
    const rate = Math.max(0.5, Math.min(2.0, st.bpm / song.bpm));
    let bd = (((m.currentSec - song.grooveStartSec) / (60 / song.bpm)) - m.taktBeat) % 1; bd = (bd + 1) % 1; if (bd > 0.5) bd -= 1;
    const errMs = Math.abs(bd) * (60 / song.bpm) / m.playbackRate * 1000;
    check(song.grooveStartSec > 10 && m.currentSec >= song.grooveStartSec - 0.1 && m.currentSec < song.grooveEndSec && !m.paused,
      song.id + ": plays from mid-song groove (t=" + m.currentSec.toFixed(2) + "s, groove " + song.grooveStartSec + "-" + song.grooveEndSec + "s)");
    check(Math.abs(m.playbackRate - rate) < 0.01 && Math.abs(m.driftMs) < 80 && errMs < 80,
      song.id + ": tempo-matched to Takt (rate=" + m.playbackRate.toFixed(3) + "x, expected=" + rate.toFixed(3) + "x) and beat-locked (beatErr=" + errMs.toFixed(0) + " ms, driftMs=" + m.driftMs + ")");
  }
  await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"song:hot-salsa\"]'); if (b) b.click(); return !!b; })()");
  await sleep(800);

  // Manual nudge buttons (+50ms, +1b, reset)
  await ev("Array.from(document.querySelectorAll('.music-nudge-btn')).find(b => b.textContent === '+50').click()");
  await sleep(150);
  const n50 = await ev("window.salsaStudioCapture.status().music.nudgeMs");
  await ev("Array.from(document.querySelectorAll('.music-nudge-btn')).find(b => b.textContent === '+1b').click()");
  await sleep(150);
  const n1b = await ev("window.salsaStudioCapture.status().music.nudgeMs");
  await ev("document.getElementById('sound-music-nudge-reset').click()");
  await sleep(150);
  const n0 = await ev("window.salsaStudioCapture.status().music.nudgeMs");
  const taktBeatMs = Math.round(60000 / s1.sourceBpm);
  check(n50 === 50 && n1b === 50 + taktBeatMs && n0 === 0, "Manual sync nudge works: +50 ms, then +1 Takt beat (" + taktBeatMs + " ms at binding " + s1.sourceBpm.toFixed(2) + " BPM) (+50=" + n50 + ", +1b=" + n1b + ", reset=" + n0 + ")");

  // DSL figure (mannequin): the beat clock is the Takt, beat 0 / Count 1 maps to grooveStartSec.
  await ev("(() => { const s = document.getElementById('capture-model'); s.value = 'mannequin'; s.dispatchEvent(new Event('change', { bubbles: true })); })()");
  await sleep(1200);
  await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"song:hot-salsa\"]'); if (b) b.click(); return !!b; })()");
  await sleep(600);
  await ev("(() => { const b = document.querySelector('.transport button, #play, button[aria-label*=Play], button[title*=Play]'); if (b && !String(b.className).includes('playing')) b.click(); })()");
  let dsl = null;
  for (let i = 0; i < 24; i++) {
    await sleep(250);
    dsl = await json("window.salsaStudioCapture.status()");
    if (dsl.music && !dsl.music.paused && dsl.music.activeSrc.includes("hot-salsa") && Math.abs(dsl.music.driftMs) < 80) break;
  }
  const dslRate = Math.max(0.5, Math.min(2.0, dsl.bpm / hot.bpm));
  let dslDiff = (((dsl.music.currentSec - hot.grooveStartSec) / (60 / hot.bpm)) - dsl.music.taktBeat) % 1;
  dslDiff = (dslDiff + 1) % 1; if (dslDiff > 0.5) dslDiff -= 1;
  const dslErr = Math.abs(dslDiff) * (60 / hot.bpm) / dsl.music.playbackRate * 1000;
  check(dsl.model === "mannequin" && dsl.music.currentSec >= hot.grooveStartSec - 0.1 && dsl.music.currentSec < hot.grooveEndSec,
    "DSL figure plays Hot Salsa inside the mid-song groove (model=" + dsl.model + ", t=" + dsl.music.currentSec.toFixed(2) + "s, grooveStart=" + hot.grooveStartSec + ")");
  check(Math.abs(dsl.music.playbackRate - dslRate) < 0.01 && Math.abs(dsl.music.driftMs) < 80 && dslErr < 80,
    "DSL figure song locked to beat clock / Takt (rate=" + dsl.music.playbackRate.toFixed(3) + "x, taktBeat=" + dsl.music.taktBeat.toFixed(3) + ", beatErr=" + dslErr.toFixed(0) + " ms, driftMs=" + dsl.music.driftMs + ")");

  // Calibrated Library of Dance take: Count 1 is binding firstCountAt, song starts at its groove.
  await ev("(() => { const s = document.getElementById('capture-model'); s.value = 'prompthmr-clothed'; s.dispatchEvent(new Event('change', { bubbles: true })); })()");
  await sleep(800);
  await selectClip("BasicStep");
  await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"song:no-frills-salsa\"]'); if (b) b.click(); return !!b; })()");
  await sleep(500);
  await ev("(() => { const b = document.querySelector('.transport button, #play, button[aria-label*=Play], button[title*=Play]'); if (b && !String(b.className).includes('playing')) b.click(); })()");
  const nfs = songsManifest.songs.find(x => x.id === 'no-frills-salsa');
  let take = null;
  for (let i = 0; i < 24; i++) {
    await sleep(250);
    take = await json("window.salsaStudioCapture.status()");
    if (take.music && !take.music.paused && take.music.activeSrc.includes("no-frills-salsa") && Math.abs(take.music.driftMs) < 80) break;
  }
  const takeRate = Math.max(0.5, Math.min(2.0, take.bpm / nfs.bpm));
  let takeDiff = (((take.music.currentSec - nfs.grooveStartSec) / (60 / nfs.bpm)) - take.music.taktBeat) % 1;
  takeDiff = (takeDiff + 1) % 1; if (takeDiff > 0.5) takeDiff -= 1;
  const takeErr = Math.abs(takeDiff) * (60 / nfs.bpm) / take.music.playbackRate * 1000;
  check(take.music.grooveStartSec === nfs.grooveStartSec && take.music.currentSec >= nfs.grooveStartSec - 0.1 && take.music.currentSec < nfs.grooveEndSec && !take.music.paused,
    "Calibrated take plays No Frills Salsa inside the mid-song groove (t=" + take.music.currentSec.toFixed(2) + "s, firstCountAt=" + take.firstCountAt + ", taktBeat=" + take.music.taktBeat.toFixed(3) + ")");
  check(Math.abs(take.music.playbackRate - takeRate) < 0.01 && Math.abs(take.music.driftMs) < 80 && takeErr < 80,
    "Calibrated take song locked to app Takt (rate=" + take.music.playbackRate.toFixed(3) + "x, expected=" + takeRate.toFixed(3) + "x, beatErr=" + takeErr.toFixed(0) + " ms, driftMs=" + take.music.driftMs + ")");

  // Built-in rhythm mode
  await ev("(() => { const b = document.querySelector('#sound-music-source button.music-source-item[data-music-source=\"rhythm\"]'); if (b) b.click(); return !!b; })()");
  await sleep(500);
  const r1 = await json("window.salsaStudioCapture.status()");
  check(r1.music.effectiveMode === "rhythm" && r1.music.paused === true, "Built-in rhythm mode pauses external audio (paused=" + r1.music.paused + ")");

  check(errors.length === 0, "Zero console/page errors (got " + errors.length + ": " + errors.join(" | ") + ")");
} finally {
  chrome.close();
}
if (failures.length > 0) {
  console.error("FAILED:", failures.length, failures);
  process.exit(1);
}
console.log("ALL LIVE MUSIC CHECKS PASSED");
