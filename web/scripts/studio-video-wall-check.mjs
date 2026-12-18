// Headless check of the synchronized GVHMR video wall in the main Salsa Studio viewer (no dependencies; Node 22+).
// Muted Chromium (?silent=1) opens the viewer, switches Body to a capture model and checks that the capture's source
// video (web/public/mocap/salsa_basic_gvhmr_video.mp4) decodes on a wall behind the dancers and that its currentTime
// follows the unified capture count clock frame by frame: paused seeks, play at 138 bpm and at the video tempo,
// range 5-8, bar 2, once, phase, mirrored, the Video wall toggle, other body models, and a clean console. The canvas is
// sampled at points on the wall (with and without it) to prove real, non-black video pixels are rendered there; the
// take's music (salsa_basic_gvhmr_audio.m4a) must play, pause, seek, change rate and mute with the clock and stay
// within 80 ms of it. With SMPL-X Neutral (DSL / Clothed) the wall follows the DSL beat on the GVHMR count schedule.
// Usage: node scripts/studio-video-wall-check.mjs [viewerUrl] [screenshotDir]   (viewer: npx vite --port 5175 --host 127.0.0.1)
import { writeFileSync, mkdirSync } from "node:fs";
import { launchMutedChrome } from "./headless.mjs";

const viewer = process.argv[2] || "http://127.0.0.1:5175/";
const shots = process.argv[3];
const failures = [];
const check = (ok, what) => { console.log((ok ? "ok   " : "FAIL ") + what); if (!ok) failures.push(what); };
// Variant B bar selection before the counts 1-8: bar strip with draggable gold range bracket (data-range on #bar-group)
async function selectBar(n) {
  const range = () => ev("document.getElementById('bar-group').getAttribute('data-range')");
  const dragHandle = async (which, targetBar) => {
    await ev("(() => {" +
      "const h = document.querySelector('[data-bar-handle=\"" + which + "\"]');" +
      "const chip = document.querySelector('[data-bar-select=\"" + targetBar + "\"]');" +
      "const hr = h.getBoundingClientRect(); const cr = chip.getBoundingClientRect();" +
      "const cx = cr.left + cr.width / 2; const cy = hr.top + hr.height / 2;" +
      "h.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 1, clientX: hr.left + hr.width / 2, clientY: cy }));" +
      "window.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, cancelable: true, pointerId: 1, clientX: cx, clientY: cy }));" +
      "window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 1, clientX: cx, clientY: cy }));" +
    "})()");
    await sleep(200);
  };
  await ev("document.querySelector('#bar-group .bar-strip').dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))");
  await sleep(150);
  await dragHandle("start", n);
  await dragHandle("end", n);
  if ((await range()) !== n + "-" + n) throw new Error("bar " + n + " not selected via the Variant B handles (" + (await range()) + ")");
}
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const chrome = await launchMutedChrome({ port: 9364, width: 1440, height: 900 });
const errors = [];
chrome.onEvent((e) => {
  if (e.method === "Runtime.exceptionThrown") errors.push(e.params.exceptionDetails?.exception?.description || e.params.exceptionDetails?.text);
  if (e.method === "Runtime.consoleAPICalled" && (e.params.type === "error" || e.params.type === "assert"))
    errors.push(e.params.args.map((a) => a.value ?? a.description).join(" "));
  if (e.method === "Log.entryAdded" && e.params.entry.level === "error") errors.push(e.params.entry.text + " " + (e.params.entry.url || ""));
});
await chrome.send("Log.enable");
const ev = (expr) => chrome.evaluate(expr);
const json = (expr) => ev("JSON.stringify(" + expr + ")").then(JSON.parse);
const studio = () => json("window.salsaStudio || null");
const wall = async () => (await studio()).capture.videoWall;
async function setControl(sel, value) {
  await ev("(() => { const e = document.querySelector(" + JSON.stringify(sel) + "); e.value = " + JSON.stringify(value) +
    "; e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); })()");
  await sleep(250);
}
async function setBox(sel, on) {
  await ev("(() => { const e = document.querySelector(" + JSON.stringify(sel) + "); if (e.checked !== " + on + ") e.click(); })()");
  await sleep(250);
}
const click = (sel) => ev("document.querySelector(" + JSON.stringify(sel) + ").click()");
async function screenshot(name) {
  if (!shots) return;
  mkdirSync(shots, { recursive: true });
  const r = await chrome.send("Page.captureScreenshot", { format: "png" });
  writeFileSync(shots + "/" + name, Buffer.from(r.result.data, "base64"));
  console.log("     screenshot " + shots + "/" + name);
}
const FRAME = 1 / 30;
const SOURCE_BPM = 60 / 0.3111, FIRST = 1.161, SPC = 0.3111;
/** The rendered canvas shows the video on the wall: sampled points differ from the background without the wall and are
  * bright and varied (no black or flat rectangle). */
async function wallPixels(what) {
  await sleep(150);
  const p = await json("window.salsaStudioCapture.wallPixels()");
  const pts = p.samples.map((s, i) => ({ s, b: p.background[i] })).filter((x) => x.s[0] >= 0);
  const wallPts = pts.filter((x) => Math.abs(x.s[0] - x.b[0]) + Math.abs(x.s[1] - x.b[1]) + Math.abs(x.s[2] - x.b[2]) > 30);
  const lum = wallPts.map((x) => (x.s[0] + x.s[1] + x.s[2]) / 3);
  const mean = lum.reduce((a, b) => a + b, 0) / Math.max(1, lum.length);
  const std = Math.sqrt(lum.reduce((a, b) => a + (b - mean) ** 2, 0) / Math.max(1, lum.length));
  const nonBlack = lum.filter((l) => l > 25).length;
  check(p.visible && pts.length >= 30 && wallPts.length >= 0.6 * pts.length && nonBlack >= 0.6 * pts.length && std > 8,
    what + ": rendered wall pixels " + wallPts.length + "/" + pts.length + " differ from the background, " + nonBlack +
    " non-black, mean luminance " + mean.toFixed(0) + ", std " + std.toFixed(1) + " (e.g. rgb " + (wallPts[0]?.s.slice(0, 3).join(",") ?? "-") + ")");
}
/** While playing, the music runs with the clock at bpm / video tempo and within 80 ms of the clip time. */
async function audioPlaying(what, bpm, ms = 1500) {
  const drifts = []; let playingSamples = 0, n = 0, rate = 0;
  const t0 = Date.now();
  while (Date.now() - t0 < ms) {
    await sleep(100);
    const w = await wall(); n++;
    if (w.audioPlaying) playingSamples++;
    drifts.push(w.audioDriftSeconds); rate = w.audioPlaybackRate;
  }
  const sorted = [...drifts].sort((a, b) => a - b);
  const median = sorted[Math.floor(sorted.length / 2)], p90 = sorted[Math.floor(sorted.length * 0.9)];
  const want = Math.min(2, Math.max(0.5, bpm / SOURCE_BPM));
  check(playingSamples === n && Math.abs(rate - want) < 1e-3 && median < 0.08 && p90 < 0.12,
    what + ": music playing in " + playingSamples + "/" + n + " samples at rate " + rate.toFixed(4) + " (= " + bpm.toFixed(1) +
    " / " + SOURCE_BPM.toFixed(2) + "), drift median " + (median * 1000).toFixed(0) + " ms, p90 " + (p90 * 1000).toFixed(0) + " ms");
}
const seek = async (p) => { await ev("window.salsaStudioCapture.seek(" + p + ")"); };
/** Paused: after the seek settles the video shows exactly the capture's frame (and the decoder presented it). */
async function settled(what) {
  let w, s;
  for (let i = 0; i < 40; i++) { await sleep(60); s = await studio(); w = s.capture.videoWall; if (!w.seeking && w.inSync && w.readyState >= 2) break; }
  await sleep(120);
  s = await studio(); w = s.capture.videoWall;
  const decoded = Number.isFinite(w.presentedTime) && Math.abs(w.presentedTime - w.currentTime) < FRAME;
  check(w.inSync && w.targetFrame === s.capture.frame && w.syncErrorSeconds < 0.5 * FRAME + 1e-3 && decoded && w.readyState >= 2,
    what + ": count " + s.capture.count + ", clip frame " + s.capture.frame + " -> video " + w.currentTime.toFixed(4) +
    " s (target " + w.targetVideoTime.toFixed(4) + ", error " + (w.syncErrorSeconds * 1000).toFixed(1) + " ms, presented " +
    (Number.isFinite(w.presentedTime) ? w.presentedTime.toFixed(4) : "-") + ")");
  return s;
}
/** Playing: sample the wall; the video follows the clock within a frame or two and keeps moving with it. */
async function playing(what, ms = 1800) {
  const errs = [], frames = [], targets = []; let wraps = 0;
  const t0 = Date.now();
  while (Date.now() - t0 < ms) {
    await sleep(90);
    const s = await studio(); const w = s.capture.videoWall;
    // a loop wrap (range end -> start, bar 8 -> 1) jumps the target back; that one sample still shows the old frame
    // while the seek to the new one is in flight, so it is counted as a wrap, not as a sync error
    const wrapped = targets.length > 0 && w.targetFrame < targets[targets.length - 1] - 2;
    if (wrapped) wraps++; else errs.push(Math.abs(w.shownFrame - w.targetFrame));
    frames.push(w.shownFrame); targets.push(w.targetFrame);
  }
  const sorted = [...errs].sort((a, b) => a - b);
  const median = sorted[Math.floor(sorted.length / 2)], max = sorted[sorted.length - 1];
  const moved = new Set(frames).size;
  check(median <= 1 && max <= 3 && moved >= 4, what + ": shown vs target frame median " + median + ", max " + max +
    " frame(s) over " + errs.length + " samples (+" + wraps + " loop wraps), " + moved + " distinct video frames (" + frames[0] + ".." + frames[frames.length - 1] + ")");
  return { frames, targets };
}

await chrome.open(viewer);
let s;
for (let i = 0; i < 150; i++) { await sleep(200); s = await studio().catch(() => null); if (s && s.frames > 5) break; }
check(s && s.frames > 5 && s.capture.model === "mannequin", "viewer opens with the mannequins");
check(!s.capture.videoWall.visible && !s.capture.videoWallSetting, "no video wall with the mannequins by default");
check(!(await ev("document.getElementById('capture-video-wall').disabled")) && !(await ev("document.getElementById('capture-video-audio').disabled")),
  "Video wall and Video audio checkboxes enabled with the mannequins");
check((await ev("document.getElementById('capture-bpm-entry').textContent")) === "138 BPM" &&
  /^193 BPM$/.test(await ev("document.getElementById('capture-bpm-video').textContent")) &&
  !(await ev("document.getElementById('capture-bpm-entry').disabled")) && !(await ev("document.getElementById('capture-bpm-video').disabled")),
  "tempo buttons '138 BPM' and 'Video 193' (" + (await ev("document.getElementById('capture-bpm-video').title")) + ") side by side, enabled");
const audioHead = await fetch(new URL("mocap/salsa_basic_gvhmr_audio.m4a", viewer), { headers: { Range: "bytes=0-99" } });
check([200, 206].includes(audioHead.status) && /audio\/mp4/.test(audioHead.headers.get("content-type")), "audio file served: HTTP " + audioHead.status + " " + audioHead.headers.get("content-type"));
const videoHead = await fetch(new URL("mocap/salsa_basic_gvhmr_video.mp4", viewer), { headers: { Range: "bytes=0-99" } });
check([200, 206].includes(videoHead.status) && /video\/mp4/.test(videoHead.headers.get("content-type")), "video file served: HTTP " + videoHead.status + " " + videoHead.headers.get("content-type"));

await setControl("#capture-model", "gvhmr");
for (let i = 0; i < 150; i++) { await sleep(200); s = await studio(); const w = s.capture.videoWall; if (s.capture.state === "ready" && w.readyState >= 2 && w.videoWidth > 0) break; }
let w = s.capture.videoWall;
check(s.capture.active && s.capture.videoWallSetting && !(await ev("document.getElementById('capture-video-wall').disabled")) &&
  (await ev("document.getElementById('capture-video-wall').checked")), "Capture mode: Video wall checkbox enabled and on by default");
check(w.visible && w.readyState >= 2 && w.videoWidth === 1280 && w.videoHeight === 720 && /salsa_basic_gvhmr_video\.mp4$/.test(w.src),
  "video loaded: " + w.src.replace(/^.*\//, "") + " " + w.videoWidth + "x" + w.videoHeight + ", readyState " + w.readyState + ", " + (+w.duration).toFixed(3) + " s");
check(w.muted && w.playsInline && w.preload === "auto" && w.paused, "video muted, playsInline, preload=auto, never playing by itself");
check(Math.abs(w.duration - 340 / 30) < 0.05, "video duration " + (+w.duration).toFixed(4) + " s = 340 frames at 30 fps");
for (let i = 0; i < 50 && !(await wall()).audioReady; i++) await sleep(100);
w = await wall();
check(w.audioReady && /salsa_basic_gvhmr_audio.m4a$/.test(w.audioUrl) && !w.audioMuted && !w.audioPlaying && w.audioPreservesPitch,
  "music loaded: " + w.audioUrl.replace(/^.*\//, "") + " (readyState " + w.audioReadyState + "), audible, paused with the clock, pitch preserved");
check(w.textureUploads >= 1, "texture uploaded on loadeddata/seeked (" + w.textureUploads + " uploads)");

// geometry: behind the dancers as seen from the camera, on the floor, 16:9, 2.6-3.2 m tall
const view = await json("window.salsaStudioCapture.view()");
const [cx, , cz] = view.camera, [tx, , tz] = view.target;
const dir = [tx - cx, tz - cz]; const dl = Math.hypot(...dir); dir[0] /= dl; dir[1] /= dl;
const depth = (x, z) => (x - cx) * dir[0] + (z - cz) * dir[1];
const d = view.dancers;
const dancerDepth = Math.max(...[[d[0], d[2]], [d[3], d[2]], [d[0], d[5]], [d[3], d[5]]].map(([x, z]) => depth(x, z)));
const [px, py, pz] = w.planePosition; const [pw, ph] = w.planeSize;
const half = pw / 2, nx = Math.cos(w.planeYaw), nz = -Math.sin(w.planeYaw); // the plane's horizontal edge direction
const wallNear = Math.min(depth(px - nx * half, pz - nz * half), depth(px + nx * half, pz + nz * half));
check(wallNear > dancerDepth + 1.0, "wall behind the dancers: nearest wall edge " + wallNear.toFixed(2) + " m deep vs farthest dancer point " + dancerDepth.toFixed(2) + " m (camera " + view.camera.map((v) => v.toFixed(2)) + ")");
check(Math.abs(w.planeBottom) < 1e-6 && ph >= 2.6 && ph <= 3.2 && Math.abs(pw / ph - 1280 / 720) < 1e-6,
  "wall " + pw.toFixed(2) + " x " + ph.toFixed(2) + " m (16:9), bottom on the floor y = " + w.planeBottom.toFixed(3) + ", centre " + w.planePosition.map((v) => v.toFixed(2)));
const toCam = [cx - px, cz - pz]; const tl = Math.hypot(...toCam);
check((Math.sin(w.planeYaw) * toCam[0] + Math.cos(w.planeYaw) * toCam[1]) / tl > 0.99, "wall faces the camera");
check(Math.abs(w.planeYaw) < 1e-9 && Math.abs(px) < 1e-9 && pz < -2.5, "wall parallel to the slot line at the dancers' feet (yaw " + w.planeYaw + ", along x at z = " + pz.toFixed(2) + ", centred x = " + px.toFixed(2) + ")");

// paused seeks
for (const p of [0, 0.5, 3.25, 6.75, 7.5]) { await seek(p); await settled("paused seek to " + p); }
await seek(4.5);
await settled("screenshot position");
await wallPixels("Capture mode, paused");
w = await wall();
check(!w.audioPlaying && w.audioDriftSeconds < 0.08, "paused: music paused at the clip time (drift " + (w.audioDriftSeconds * 1000).toFixed(0) + " ms)");
await screenshot("studio-video-wall.png");

// play at 138 bpm (entry tempo) and at the video tempo
await click("#capture-bpm-entry"); await sleep(200);
await click("button.count"); await sleep(500);
s = await studio(); check(s.playing && s.capture.bpm === 138, "playing at " + s.capture.bpm + " bpm");
const p138 = await playing("138 bpm");
await audioPlaying("138 bpm", 138);
await wallPixels("Capture mode, playing at 138 bpm");
await setBox("#capture-video-audio", false);
w = await wall();
check(w.audioMuted && w.audioPlaying && !(await studio()).capture.videoAudioSetting, "Video audio off: music muted (keeps running in sync)");
await setBox("#capture-video-audio", true);
check(!(await wall()).audioMuted, "Video audio on: music audible again");
await click("#capture-bpm-video"); await sleep(400);
s = await studio(); check(s.playing && Math.round(s.capture.bpm) === 193, "Video tempo " + s.capture.bpm.toFixed(1) + " bpm while playing");
const p193 = await playing("Video 193");
await audioPlaying("Video 193", (await studio()).capture.bpm);
await wallPixels("Capture mode, playing at Video 193");
await click("button.count"); await sleep(300);
check(!(await studio()).playing && !(await wall()).audioPlaying, "Pause: video and music stop");
await settled("paused after play");

// full-clip default (1-32) + 8-count presets (1-8..25-32) + custom From-To across clip
{
  const opts = await json("[...document.querySelectorAll('#capture-range option')].map(o => o.value)");
  check(opts.join(",") === "1-32,1-8,9-16,17-24,25-32,custom" && !opts.includes("1-4") && !opts.includes("5-8"),
    "range selector options: " + opts.join(", "));
  s = await studio();
  check(s.capture.range === "1-32" && s.capture.from === 1 && s.capture.to === 32 && s.capture.playedFrom === 1 && s.capture.playedTo === 32,
    "default range is full clip: " + s.capture.range + " (" + s.capture.from + "-" + s.capture.to + ")");
  await setControl("#capture-from", "1");
  await setControl("#capture-to", "24");
  s = await studio();
  check(s.capture.range === "custom" && s.capture.from === 1 && s.capture.to === 24 && s.capture.playedFrom === 1 && s.capture.playedTo === 24,
    "custom From=1 To=24 applies (" + s.capture.from + "-" + s.capture.to + ", range=" + s.capture.range + ")");
  await setControl("#capture-range", "9-16");
  s = await studio();
  check(s.capture.range === "9-16" && s.capture.bar === 2 && s.capture.from === 9 && s.capture.to === 16,
    "selecting 9-16 sets From=9 To=16 on bar 2 (" + s.capture.range + ")");
}

// from-to sub-range 13-16 (counts 5-8 of bar 2), once, phase
await setControl("#capture-from", "13");
await setControl("#capture-to", "16");
s = await studio(); check(s.capture.from === 13 && s.capture.to === 16 && s.capture.bar === 2 && s.capture.range === "custom", "from-to 13-16 (5-8 on bar 2, range=custom)");
await seek(0.25); s = await settled("range 5-8 bar 2, paused at the range start");
const startFrame = s.capture.videoWall.targetFrame;
await click("#capture-bpm-entry"); await sleep(200);
await click("button.count"); await sleep(300);
const pr = await playing("range 5-8 bar 2 playing (looping)", 2600);
w = await wall();
check(w.audioResyncs > 0 && w.audioDriftSeconds < 0.12, "range loop: music resynced at the loop (" + w.audioResyncs + " resyncs, drift " + (w.audioDriftSeconds * 1000).toFixed(0) + " ms)");
const span = [Math.min(...pr.targets), Math.max(...pr.targets)];
check(span[0] >= startFrame - 1 && span[1] - span[0] < 4 * 0.3111 * 29.97 + 3, "video stays within counts 5-8 of bar 2 (frames " + span[0] + "-" + span[1] + ", start " + startFrame + ")");
await click("button.count"); await sleep(300);
await setBox("#capture-once", true);
await click("#capture-bpm-video"); await sleep(200);
await seek(0); await sleep(150);
await click("button.count");
for (let i = 0; i < 40; i++) { await sleep(150); s = await studio(); if (s.capture.finished) break; }
s = await settled("once: ended on the range's last frame");
check(s.capture.finished && s.capture.count === 8, "once: finished at count " + s.capture.count);
if ((await studio()).playing) { await click("button.count"); await sleep(300); }
await setBox("#capture-once", false);
await setControl("#capture-phase", "2");
await seek(0); s = await settled("phase 2");
check(s.capture.phase === 2 && s.capture.count === 7, "phase 2 starts the range on count " + s.capture.count);
await setControl("#capture-phase", "0");
await setControl("#capture-range", "1-8");
await selectBar(1);

// mirrored
await setBox("#capture-mirror", true);
await seek(2.5); s = await settled("mirrored");
check(s.capture.videoWall.mirrored && s.capture.mirrored, "mirrored flips the wall with the capture");
await setBox("#capture-mirror", false);
check(!(await wall()).mirrored, "unmirrored again");

// toggle off and on (does not restart or move the clock)
await click("button.count"); await sleep(400);
await setBox("#capture-video-wall", false);
s = await studio();
check(!s.capture.videoWall.visible && !s.capture.videoWallSetting && s.playing && !s.capture.videoWall.audioPlaying, "Video wall off: wall hidden, music paused, playback continues");
await setBox("#capture-video-wall", true);
await sleep(300);
check((await wall()).visible, "Video wall on again");
await playing("after toggling the wall back on", 1200);
await audioPlaying("after toggling the wall back on", (await studio()).capture.bpm, 1000);
await click("button.count"); await sleep(300);

// another capture model keeps the wall on the clock
await setControl("#capture-model", "smplx");
for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.capture.state === "ready") break; }
await seek(1.5); await settled("SMPL-X Neutral (Capture)");
// procedural models: DSL starts without the wall (switchable), Clothed with it; the wall follows the DSL beat
await setControl("#capture-model", "smplx-dsl");
await sleep(500);
s = await studio();
check(!s.capture.videoWall.visible && !(await ev("document.getElementById('capture-video-wall').disabled")), "SMPL-X Neutral (DSL): wall off by default, checkbox enabled");
await setBox("#capture-video-wall", true);
async function beatSynced(what) {
  let s, w;
  for (let i = 0; i < 40; i++) { await sleep(60); s = await studio(); w = s.capture.videoWall; if (!w.seeking && w.inSync) break; }
  await sleep(120); s = await studio(); w = s.capture.videoWall;
  const b = ((s.beat % 8) + 8) % 8, want = FIRST + b * SPC;
  check(w.visible && Math.abs(w.targetClipTime - want) < 1e-6 && w.inSync,
    what + ": beat " + s.beat.toFixed(2) + " -> clip " + w.targetClipTime.toFixed(4) + " s (= " + FIRST + " + " + b.toFixed(2) + " x " + SPC + "), video " + w.currentTime.toFixed(4) + " s in sync");
}
for (const p of [0.5, 4.5]) { await ev("window.salsaStudioSmplx.seek(" + p + ")"); await beatSynced("SMPL-X Neutral (DSL) + wall, beat " + p); }
await wallPixels("SMPL-X Neutral (DSL), wall switched on");
await setControl("#capture-model", "smplx-clothed");
for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.smplxDsl.state === "ready" || s.smplxDsl.state === "missing") break; }
s = await studio();
check(s.capture.videoWall.visible && s.capture.videoWallSetting, "SMPL-X Neutral (Clothed): wall on by default");
for (const p of [2.5, 6.5]) { await ev("window.salsaStudioSmplx.seek(" + p + ")"); await beatSynced("SMPL-X Neutral (Clothed), beat " + p); }
await wallPixels("SMPL-X Neutral (Clothed), paused");
await click("#capture-bpm-entry"); await sleep(200);
await click("button.count"); await sleep(400);
s = await studio(); check(s.playing && s.capture.bpm === 138, "Clothed: 138 BPM button + Play");
await playing("Clothed, BasicStep at 138 bpm", 1500);
await audioPlaying("Clothed at 138 bpm", 138, 1200);
await click("#capture-bpm-video"); await sleep(400);
await playing("Clothed at Video 193", 1500);
await audioPlaying("Clothed at Video 193", (await studio()).capture.bpm, 1200);
await wallPixels("SMPL-X Neutral (Clothed), playing");
await click("button.count"); await sleep(300);
await ev("window.salsaStudioSmplx.seek(4.5)"); await beatSynced("Clothed screenshot position");
await screenshot("studio-video-wall-clothed.png");
await setControl("#capture-model", "mannequin");
await sleep(400);
check(!(await wall()).visible && !(await wall()).audioPlaying, "Mannequin: no video wall (off by default), no music");
check(errors.length === 0, "zero console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
chrome.close();
console.log(failures.length ? failures.length + " check(s) failed" : "all video wall checks passed");
process.exit(failures.length ? 1 : 0);
