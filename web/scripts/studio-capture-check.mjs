// Headless check of the main Salsa Studio viewer (index.html) with the integrated capture models (no dependencies;
// Node 22+). Muted Chromium (?silent=1, --mute-audio) opens the viewer, starts with the procedural mannequins, switches
// the body model through the capture bar to every capture GLB (GVHMR, Stand-in, SMPL-X, SMPL-H; a model whose GLB is
// missing in web/public/mocap is reported and skipped), drives onCounts(5, 8), onBar(2), once, phase and the tempo
// through the controls, and checks that band and count voice follow the same count clock as the animation.
// Usage: node scripts/studio-capture-check.mjs [viewerUrl] [screenshotDir]   (viewer: npx vite --port 5175 --host 127.0.0.1)
import { existsSync, writeFileSync, mkdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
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
const SPC = 0.3111, SOURCE_BPM = 60 / SPC;
const MODELS = [
  { id: "flowhmr-clothed", glb: "salsa_basic_flowhmr_smplx_clothed.glb", minBound: 22 },
];
const present = MODELS.filter((m) => existsSync(fileURLToPath(new URL("../public/mocap/" + m.glb, import.meta.url))));
MODELS.filter((m) => !present.includes(m)).forEach((m) => console.log("skip " + m.id + ": web/public/mocap/" + m.glb + " is not there yet"));

const chrome = await launchMutedChrome({ port: 9362, width: 1440, height: 900 });
const errors = [];
chrome.onEvent((e) => {
  if (e.method === "Runtime.exceptionThrown") errors.push(e.params.exceptionDetails?.exception?.description || e.params.exceptionDetails?.text);
  if (e.method === "Runtime.consoleAPICalled" && (e.params.type === "error" || e.params.type === "assert"))
    errors.push(e.params.args.map((a) => a.value ?? a.description).join(" "));
  if (e.method === "Log.entryAdded" && e.params.entry.level === "error") errors.push(e.params.entry.text + " " + (e.params.entry.url || ""));
});
await chrome.send("Log.enable");
const ev = (expr) => chrome.evaluate(expr);
const studio = () => ev("JSON.stringify(window.salsaStudio || null)").then(JSON.parse);
const cap = () => ev("JSON.stringify(window.salsaStudioCapture.status())").then(JSON.parse);
const seek = (p) => ev("window.salsaStudioCapture.seek(" + p + "); JSON.stringify(window.salsaStudioCapture.pose())").then(JSON.parse);
const same = (a, b, eps = 1e-4) => a.length === b.length && a.every((v, i) => Math.abs(v - b[i]) < eps);
async function setControl(id, value) {   // like a user: set the control and fire its events
  await ev("(() => { const e = document.getElementById('" + id + "'); " +
    (typeof value === "boolean" ? "e.checked = " + value + ";" : "e.value = '" + value + "';") +
    " e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); })()");
  await sleep(150);
}
const clickSel = async (sel) => { await ev("document.querySelector(" + JSON.stringify(sel) + ").click()"); await sleep(150); };
const clickTempo = (bpm) => ev("[...document.querySelectorAll('.transport .tempo button')].find(b => b.textContent === '" + bpm + "').click()");
async function screenshot(name) {
  if (!shots) return;
  mkdirSync(shots, { recursive: true });
  const r = await chrome.send("Page.captureScreenshot", { format: "png" });
  writeFileSync(shots + "/" + name, Buffer.from(r.result.data, "base64"));
  console.log("     screenshot " + shots + "/" + name);
}
async function waitFrames() {
  for (let i = 0; i < 150; i++) { await sleep(200); const s = await studio().catch(() => null); if (s && s.frames > 5) return s; }
  return await studio();
}
async function waitModel(id) {
  let c;
  for (let i = 0; i < 150; i++) { await sleep(200); c = await cap(); if (c.model === id && (c.state === "ready" || c.state === "missing")) break; }
  await sleep(300);
  return await cap();
}

// 1. default: FlowHMR (Clothed, Capture); simplified 3-option Body dropdown; switching to Mannequin disables capture controls
await chrome.open(viewer);
let s = await waitFrames();
await waitModel("flowhmr-clothed");
s = await studio();
check(s && s.frames > 5, "viewer renders (" + s?.frames + " frames)");
check(s.capture.model === "flowhmr-clothed" && s.capture.active && s.capture.visible === true, "default body model: FlowHMR (Clothed, Capture), GLB shown");
const options = await ev("JSON.stringify([...document.getElementById('capture-model').options].map(o => o.value))").then(JSON.parse);
const labels = await ev("JSON.stringify([...document.getElementById('capture-model').options].map(o => o.textContent))").then(JSON.parse);
check(options.join() === "mannequin,smplx-clothed,flowhmr-clothed", "model switch offers exactly 3 options: " + options.join(", "));
check(labels.join("|") === "Mannequin|SMPL-X Neutral (Clothed)|FlowHMR (Clothed, Capture)", "model labels: " + labels.join(" | "));
// Switch to Mannequin to verify procedural mode and capture-entry tempo transition
await setControl("capture-model", "mannequin");
await sleep(400);
s = await studio();
check(s.capture.model === "mannequin" && !s.capture.active && s.capture.visible === false, "Mannequin mode: no GLB shown");
check(s.leaderShown && s.followerShown, "both mannequins shown");
check(await ev("['capture-range','capture-from','capture-to','capture-once','capture-mirror','capture-phase'].every(id => document.getElementById(id).disabled)"),
  "capture-only controls disabled with the mannequins");
check(await ev("['capture-bpm-entry','capture-bpm-video','capture-video-wall','capture-video-audio','capture-figure'].every(id => !document.getElementById(id).disabled)"),
  "tempo buttons (140 BPM, Video 193), Video wall, Video audio and Figure enabled with every model");
const procBpm = s.capture.bpm;
check(errors.length === 0, "Mannequin mode: 0 console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
await screenshot("studio-mannequin.png");

// 2. every capture model through the switch
let first = true;
for (const m of present) {
  await setControl("capture-model", m.id);
  const c = await waitModel(m.id);
  const label = "model " + m.id;
  check(c.state === "ready" && c.visible && !c.error, label + ": GLB loaded and shown [" + c.asset + "]" + (c.error ? " (" + c.error + ")" : ""));
  if (first) check(c.bpm === 140, "entering capture from the mannequins (" + procBpm + " bpm) starts at 140 bpm -> " + c.bpm);
  first = false;
  const st = await studio();
  check(!st.leaderShown && !st.followerShown, label + ": mannequins hidden");
  check(c.animations.includes("LeaderCapture") && c.animations.includes("FollowerCapture") && c.dancers.length === 2, label + ": dancers " + c.dancers.join(","));
  const rig = await ev("JSON.stringify(window.salsaStudioCapture.rig())").then(JSON.parse);
  check(Object.keys(rig).length === 2 && Object.values(rig).every((r) => r.animatedBones >= m.minBound),
    label + ": " + Object.entries(rig).map(([d, r]) => d + " " + r.animatedBones + "/" + r.bones + " bones bound").join(", "));
  // range selector: full-clip default + 8-count blocks (no 1-4 / 5-8)
  const rangeOpts = await ev("JSON.stringify([...document.querySelectorAll('#capture-range option')].map(o => o.value))").then(JSON.parse);
  const wantOpts = m.id === "standin" ? "1-16,1-8,9-16,custom" : "1-32,1-8,9-16,17-24,25-32,custom";
  check(rangeOpts.join(",") === wantOpts && !rangeOpts.includes("1-4") && !rangeOpts.includes("5-8"),
    label + ": range options " + rangeOpts.join(","));
  if (m.id === present[0].id) {
    check(c.range === "1-32" && c.from === 1 && c.to === 32 && c.playedFrom === 1 && c.playedTo === 32 && c.clipBar === 1,
      label + ": default range is full clip (" + c.range + ", from=" + c.from + ", to=" + c.to + ", clipBar=" + c.clipBar + ")");
    await seek(24.25);
    const c4 = await cap();
    check(c4.clipBar === 4 && c4.count === 1, label + ": full clip reaches bar 4 count 1 at position 24 (clipBar=" + c4.clipBar + ", count=" + c4.count + ")");
    await setControl("capture-from", "1");
    await setControl("capture-to", "24");
    await seek(23.25);
    const cCustom = await cap();
    await seek(24.25);
    const cWrap = await cap();
    check(cCustom.range === "custom" && cCustom.from === 1 && cCustom.to === 24 && cCustom.playedFrom === 1 && cCustom.playedTo === 24 && cCustom.clipBar === 3 && cCustom.count === 8 && cWrap.clipBar === 1 && cWrap.count === 1,
      label + ": custom From=1 To=24 loops over 1..24 (bar@23=" + cCustom.clipBar + ", wrap@24=bar " + cWrap.clipBar + " count " + cWrap.count + ")");
    await setControl("capture-range", "17-24");
    await seek(0.25);
    const c3 = await cap();
    check(c3.range === "17-24" && c3.bar === 3 && c3.from === 17 && c3.to === 24 && c3.clipBar === 3,
      label + ": selecting 17-24 sets From=17 To=24 on bar 3 (" + c3.range + ")");
  }
  // all counts of bar 1, looped: positions 0..7 show counts 1..8, every count a new pose
  await setControl("capture-range", "1-8");
  const poses = [], counts = [];
  for (let p = 0; p < 8; p++) { poses.push(await seek(p)); counts.push((await cap()).count); }
  check(counts.join() === "1,2,3,4,5,6,7,8", label + ": counts 1-8 at positions 0-7 -> " + counts.join(","));
  check(poses.every((p, i) => i === 0 || !same(p, poses[i - 1])), label + ": animates on every count");
  // from-to sub-range 5-8 shifted onto bar 2 (13-16), once, phase 0.5
  await selectBar(2);
  // sub-range 5-8 within bar 2 (clip counts 13-16) via the From / To fields
  await setControl("capture-from", "13");
  await setControl("capture-to", "16");
  await setControl("capture-once", true);
  await setControl("capture-phase", "0.5");
  const p0 = await seek(0);
  let k = await cap();
  check(k.from === 13 && k.to === 16 && k.bar === 2 && k.range === "custom" && k.once && k.phase === 0.5 && k.count === 5, label + ": controls 13-16 (5-8 bar 2) once phase 0.5 -> count " + k.count);
  const p1 = await seek(1.5);
  k = await cap();
  check(k.count === 7 && k.clipBar === 2 && !k.finished, label + ": position 1.5 -> count " + k.count + " in clip bar " + k.clipBar);
  check(!same(p0, p1), label + ": the range animates");
  await seek(3.6);
  k = await cap();
  check(k.finished && k.count === 8, label + ": once ends on count 8 (finished " + k.finished + ")");
  // mirrored
  await setControl("capture-mirror", true);
  check((await cap()).mirrored === true, label + ": mirrored");
  await setControl("capture-mirror", false);
  // tempo: Video button = the dancers' tempo; back to 140
  await clickSel("#capture-bpm-video");
  const kv = await cap();
  check(Math.abs(kv.bpm - kv.sourceBpm) < 0.01 && (m.id === "standin" || Math.abs(kv.bpm - SOURCE_BPM) < 0.01),
    label + ": Video button -> " + kv.bpm.toFixed(2) + " bpm (the clip's measured tempo)");
  await clickSel("#capture-bpm-entry");
  check((await cap()).bpm === 140, label + ": 140 button");
  await setControl("capture-once", false);
  await setControl("capture-phase", "0");
  await selectBar(1);
  await setControl("capture-range", "1-8");
  check(errors.length === 0, label + ": 0 console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
  await screenshot("studio-" + m.id + ".png");
}

// 3. band and count voice on the capture's count clock (silent output)
if (present.length) {
  await setControl("capture-model", present[0].id);
  await waitModel(present[0].id);
  await setControl("capture-from", "5");
  await setControl("capture-to", "8");
  const words0 = (await ev("JSON.stringify(window.salsaStudioCapture.words())").then(JSON.parse)).length;
  check(await ev("window.salsaStudioVoice.masterOn === false"), "spoken counts are off by default");
  await clickSel('button[data-voice="master"]'); // enable spoken counts for the voice scheduling checks
  await clickSel("button.count");
  await sleep(3000);
  await clickTempo(180);                  // a tempo change while sound is scheduled
  await sleep(3000);
  let c = await cap();
  // a tempo change stops the words not yet started and schedules them again on the new clock: the later entry replaces
  const logged = (await ev("JSON.stringify(window.salsaStudioCapture.words())").then(JSON.parse)).filter((w) => w.capture);
  const byBeat = new Map(); logged.forEach((w) => byBeat.set(w.beat, w));
  const words = [...byBeat.values()].sort((a, b) => a.beat - b.beat);
  console.log("     " + logged.length + " words logged, " + words.length + " beats, " + (logged.length - words.length) + " rescheduled by the tempo change");
  check(c.scheduledHits > 20, "band scheduled " + c.scheduledHits + " capture hits");
  check(c.bandLockErrors === 0 && c.voiceLockErrors === 0, "audio locked to the animated count (lock errors band " + c.bandLockErrors + ", voice " + c.voiceLockErrors + ")");
  check(words.length >= 8 && words.every((w) => w.count >= 5 && w.count <= 8), "range 5-8 speaks only 5-8: " + words.slice(-9).map((w) => w.count).join(","));
  // the count voice's default leaves the rest count 8 silent (CountVoice, as with the mannequins): a word every beat
  // except on 8, and the count of every word advances exactly with its beat (mod the 4-count range)
  check(words.every((w, i) => i === 0 || (w.beat - words[i - 1].beat >= 1 && w.beat - words[i - 1].beat <= 2)),
    "no doubled beat and no gap beyond the silent 8 across the tempo change (beats " + words.map((w) => w.beat).join(",") + ")");
  check(words.every((w, i) => i === 0 || ((w.count - words[i - 1].count + 8) % 4) === ((w.beat - words[i - 1].beat) % 4)),
    "each word's count advances with its beat in the 5-8 cycle");
  check(words.every((w, i) => i === 0 || w.beat - words[i - 1].beat === 1 || (words[i - 1].count === 7 && w.count === 5)),
    "only count 8 (the rest) is skipped");
  // once: the range plays one time and then nothing sounds
  await setControl("capture-once", true);      // restarts the range at its first count
  await sleep(4000);                           // 4 counts at 180 bpm = 1.33 s
  c = await cap();
  const hitsDone = c.scheduledHits;
  const wordsDone = (await ev("JSON.stringify(window.salsaStudioCapture.words())").then(JSON.parse)).length;
  await sleep(1500);
  c = await cap();
  const wordsLater = (await ev("JSON.stringify(window.salsaStudioCapture.words())").then(JSON.parse)).length;
  check(c.finished && c.scheduledHits === hitsDone && wordsLater === wordsDone, "once: silent after the range (hits " + hitsDone + " -> " + c.scheduledHits + ", words " + wordsDone + " -> " + wordsLater + ")");
  check(c.bandLockErrors === 0 && c.voiceLockErrors === 0, "still 0 lock errors");
  await setControl("capture-once", false);
  await clickSel("button.count");    // pause
  check((await studio()).playing === false, "paused");
  // persistence across a reload (sessionStorage)
  await sleep(800);
  await chrome.open(viewer);
  await waitFrames();
  c = await waitModel(present[0].id);
  check(c.model === present[0].id && c.from === 5 && c.to === 8 && c.state === "ready", "reload keeps model " + c.model + " and counts " + c.from + "-" + c.to);
  await setControl("capture-range", "1-8");
}

// 3b. SMPL-X Neutral (Capture): band and count voice locked at 140 bpm and at the video tempo (Video 193)
if (present.some((m) => m.id === "flowhmr-clothed")) {
  await setControl("capture-model", "flowhmr-clothed");
  let c = await waitModel("flowhmr-clothed");
  await setControl("capture-range", "1-8");
  await clickSel("#capture-bpm-entry");
  const before = await cap();
  await clickSel("button.count");
  await sleep(2500);
  const at140 = await cap();
  await clickSel("#capture-bpm-video");
  await sleep(2500);
  c = await cap();
  const logged = (await ev("JSON.stringify(window.salsaStudioCapture.words())").then(JSON.parse)).filter((w) => w.capture);
  const byBeat = new Map(); logged.forEach((w) => byBeat.set(w.beat, w));
  const words = [...byBeat.values()].sort((a, b) => a.beat - b.beat).filter((w) => w.time > 0);
  check(at140.bpm === 140 && at140.scheduledHits > before.scheduledHits, "SMPL-X capture at 140 bpm: " + (at140.scheduledHits - before.scheduledHits) + " hits scheduled");
  check(Math.abs(c.bpm - SOURCE_BPM) < 0.01 && c.scheduledHits > at140.scheduledHits, "SMPL-X capture at Video " + c.bpm.toFixed(1) + " bpm: " + (c.scheduledHits - at140.scheduledHits) + " more hits");
  check(c.bandLockErrors === before.bandLockErrors && c.voiceLockErrors === before.voiceLockErrors,
    "SMPL-X capture: 0 new lock errors across 140 -> Video 193 (band " + c.bandLockErrors + ", voice " + c.voiceLockErrors + ")");
  const recent = words.slice(-12);
  check(recent.every((w, i) => i === 0 || (w.beat - recent[i - 1].beat >= 1 && w.beat - recent[i - 1].beat <= 2)),
    "SMPL-X capture: no doubled or skipped count across the tempo change (beats " + recent.map((w) => w.beat).join(",") + ")");
  await clickSel("button.count");
  check((await studio()).playing === false && (await cap()).state === "ready", "SMPL-X capture paused, GLB ready");
}

// 3b. Whole-dancer floor alignment gizmo (ring + 4 directional floor arrows) on Spot Turn
if (existsSync(fileURLToPath(new URL("../public/mocap/salsa_spot_turn_gvhmr_smplx_clothed.glb", import.meta.url)))) {
  await ev("localStorage.removeItem('salsa-studio.capture-dancer-alignment.v1')");
  await setControl("capture-figure", "Spot Turn");
  for (let i = 0; i < 60 && ((await cap()).state !== "ready" || (await studio()).figure !== "Spot Turn"); i++) await sleep(200);
  await sleep(300);
  // Enter Edit mode (pauses playback and reveals the floor ring + 4 arrows around Leader & Follower)
  await clickSel("button.edit-toggle");
  await sleep(350);

  const alignStatus = () => ev("JSON.stringify(window.salsaDancerAlign.status())").then(JSON.parse);
  const fpsNow = () => ev("JSON.stringify(window.salsaFootprintsScreen())").then(JSON.parse);
  // Spot Turn footprint rules: no pause counts 4/8, strictly ONE footprint labeled 1 per dancer, and * legend in Edit HUD
  const stFps = await fpsNow();
  const countsOf = (f) => (f.beats || []).map((b) => ((b % 8) + 8) % 8 + 1);
  const hasPause48 = stFps.some((f) => countsOf(f).includes(4) || countsOf(f).includes(8) || /(^|[^0-9])[48]([^0-9]|$)/.test(f.label || ""));
  const leaderCount1 = stFps.filter((f) => f.dancer === "Leader" && countsOf(f).includes(1));
  const followerCount1 = stFps.filter((f) => f.dancer === "Follower" && countsOf(f).includes(1));
  const editLegend = await ev("document.querySelector('.edit-legend')?.textContent || ''");
  check(!hasPause48 && leaderCount1.length === 1 && followerCount1.length === 1 && editLegend.includes("* = bearbeitet"),
    "Spot Turn footprints: no 4/8 pause marks, strictly 1 Count-1 footprint per dancer (Leader=" + leaderCount1.length +
    ", Follower=" + followerCount1.length + "), Edit HUD legend explains '*'");
  // Default OFF: no rings/arrows, footprints directly clickable
  const aOff = await alignStatus();
  const fpOff = (await fpsNow()).find((f) => f.dancer === "Leader") || (await fpsNow())[0];
  await ev("(() => { const cv = document.querySelector('#app canvas');" +
    " cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 6, clientX: " + fpOff.x + ", clientY: " + fpOff.y + " }));" +
    " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 6, clientX: " + fpOff.x + ", clientY: " + fpOff.y + " })); })()");
  await sleep(250);
  const selOff = await ev("JSON.stringify(window.salsaFootprintEdit.status())").then(JSON.parse);
  const aOff2 = await alignStatus();
  check(aOff.gizmoOn === false && aOff.visible === false && aOff.gizmos.length === 0 && selOff.selectedLabel !== "" &&
    aOff2.leader.dx === 0 && aOff2.leader.dz === 0,
    "Edit mode starts with alignment gizmo OFF (hidden, no hit-test); footprint " + selOff.selectedLabel + " directly selectable");
  await clickSel("#edit-align-toggle");
  await sleep(300);
  const clickCanvas = async (x, y) => {
    await ev("(() => { const cv = document.querySelector('#app canvas');" +
      " cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 7, clientX: " + x + ", clientY: " + y + " }));" +
      " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 7, clientX: " + x + ", clientY: " + y + " })); })()");
    await sleep(250);
  };
  const dragCanvas = async (x1, y1, x2, y2) => {
    await ev("(() => { const cv = document.querySelector('#app canvas');" +
      " cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 8, clientX: " + x1 + ", clientY: " + y1 + " }));" +
      " window.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, cancelable: true, pointerId: 8, clientX: " + ((x1 + x2) / 2) + ", clientY: " + ((y1 + y2) / 2) + " }));" +
      " window.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, cancelable: true, pointerId: 8, clientX: " + x2 + ", clientY: " + y2 + " }));" +
      " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 8, clientX: " + x2 + ", clientY: " + y2 + " })); })()");
    await sleep(250);
  };

  const a0 = await alignStatus();
  const fp0 = await fpsNow();
  const gL0 = a0.gizmos.find((g) => g.dancer === "Leader");
  const gF0 = a0.gizmos.find((g) => g.dancer === "Follower");
  check(a0.visible && a0.editMode && gL0 && gF0 && gL0.arrows.forward && gL0.arrows.backward && gL0.arrows.left && gL0.arrows.right,
    "Spot Turn Edit mode shows floor ring + 4 directional arrows for both Leader and Follower");

  // Click Leader's Forward floor arrow -> nudges Leader 5 cm forward (3D dancer + ALL Leader footprints move in lockstep; Follower untouched)
  await clickCanvas(gL0.arrows.forward.x, gL0.arrows.forward.y);
  const a1 = await alignStatus();
  const fp1 = await fpsNow();
  const lStep = Math.hypot(a1.leader.dx, a1.leader.dz);
  const lHipMove = Math.hypot((a1.leader.hipX - a0.leader.hipX) - a1.leader.dx, (a1.leader.hipZ - a0.leader.hipZ) - a1.leader.dz);
  const lFp0 = fp0.filter((f) => f.dancer === "Leader");
  const lFp1 = fp1.filter((f) => f.dancer === "Leader");
  const lFpLockstep = lFp0.length > 0 && lFp0.length === lFp1.length && lFp0.every((f, i) =>
    Math.hypot((lFp1[i].wx - f.wx) - a1.leader.dx, (lFp1[i].wz - f.wz) - a1.leader.dz) < 0.003);
  const fUntouched = Math.abs(a1.follower.dx) < 1e-6 && Math.abs(a1.follower.dz) < 1e-6 &&
    Math.hypot(a1.follower.hipX - a0.follower.hipX, a1.follower.hipZ - a0.follower.hipZ) < 0.003;
  check(Math.abs(lStep - 0.05) < 0.003 && lHipMove < 0.003 && lFpLockstep && fUntouched,
    "Clicking Leader Forward floor arrow shifts 3D Leader + all " + lFp1.length + " Leader footprints by 5.0 cm in lockstep (Follower untouched)");

  // Drag Follower's Left floor arrow -> slides Follower along its Left axis (3D Follower + ALL Follower footprints move in lockstep)
  const gF1 = a1.gizmos.find((g) => g.dancer === "Follower");
  const fArrowX = gF1.arrows.left.x, fArrowY = gF1.arrows.left.y;
  const fDragDx = (fArrowX - gF1.centerX) * 0.8;
  const fDragDy = (fArrowY - gF1.centerY) * 0.8;
  await dragCanvas(fArrowX, fArrowY, fArrowX + fDragDx, fArrowY + fDragDy);
  const a2 = await alignStatus();
  const fp2 = await fpsNow();
  const fShiftLen = Math.hypot(a2.follower.dx, a2.follower.dz);
  const fHipMove = Math.hypot((a2.follower.hipX - a0.follower.hipX) - a2.follower.dx, (a2.follower.hipZ - a0.follower.hipZ) - a2.follower.dz);
  const fFp0 = fp0.filter((f) => f.dancer === "Follower");
  const fFp2 = fp2.filter((f) => f.dancer === "Follower");
  const fFpLockstep = fFp0.length > 0 && fFp0.length === fFp2.length && fFp0.every((f, i) =>
    Math.hypot((fFp2[i].wx - f.wx) - a2.follower.dx, (fFp2[i].wz - f.wz) - a2.follower.dz) < 0.003);
  check(fShiftLen > 0.03 && fHipMove < 0.003 && fFpLockstep,
    "Dragging Follower Left floor arrow shifts 3D Follower + all " + fFp2.length + " Follower footprints by " + (fShiftLen * 100).toFixed(1) + " cm in lockstep");

  // Reload page and re-open Spot Turn -> verify localStorage persistence restores both Leader & Follower alignments
  await chrome.send("Page.navigate", { url: viewer + (viewer.includes("?") ? "&" : "?") + "silent=1" });
  for (let i = 0; i < 50 && !(await studio()); i++) await sleep(200);
  await setControl("capture-figure", "Spot Turn");
  for (let i = 0; i < 60 && ((await cap()).state !== "ready" || (await studio()).figure !== "Spot Turn"); i++) await sleep(200);
  await sleep(300);
  await clickSel("button.edit-toggle");
  await sleep(300);
  const aReload = await alignStatus();
  check(aReload.gizmoOn === false && aReload.visible === false && aReload.gizmos.length === 0 &&
    Math.abs((aReload.leader.hipX - a0.leader.hipX) - aReload.leader.dx) < 0.01 && Math.abs((aReload.follower.hipZ - a0.follower.hipZ) - aReload.follower.dz) < 0.01,
    "Gizmo OFF after reload hides rings/arrows while the alignment offsets stay applied to both dancers");
  await clickSel("#edit-align-toggle");
  await sleep(300);
  check((await alignStatus()).visible === true, "Toggle ON shows the Leader/Follower rings + arrows again");
  check(Math.abs(aReload.leader.dx - a2.leader.dx) < 1e-4 && Math.abs(aReload.leader.dz - a2.leader.dz) < 1e-4 &&
    Math.abs(aReload.follower.dx - a2.follower.dx) < 1e-4 && Math.abs(aReload.follower.dz - a2.follower.dz) < 1e-4,
    "Spot Turn dancer alignments persist across page reload (Leader " + aReload.leader.dx + "/" + aReload.leader.dz + ", Follower " + aReload.follower.dx + "/" + aReload.follower.dz + ")");

  // Reset Leader via HUD button (Follower keeps its shift), then Reset Both -> both return to 0
  await clickSel("#edit-align-leader-reset");
  const aResetL = await alignStatus();
  check(Math.abs(aResetL.leader.dx) < 1e-6 && Math.abs(aResetL.leader.dz) < 1e-6 && Math.hypot(aResetL.follower.dx, aResetL.follower.dz) > 0.03,
    "Reset Leader clears Leader shift while preserving Follower shift");
  await clickSel("#edit-align-reset-both");
  const aResetAll = await alignStatus();
  check(Math.abs(aResetAll.leader.dx) < 1e-6 && Math.abs(aResetAll.leader.dz) < 1e-6 &&
    Math.abs(aResetAll.follower.dx) < 1e-6 && Math.abs(aResetAll.follower.dz) < 1e-6,
    "Reset Both restores both Leader and Follower cleanly to (0, 0)");

  // Exit Edit mode before returning to Mannequin
  await clickSel("button.edit-toggle");
  await sleep(200);
}

// 3c. The same alignment gizmo on the video-driven BasicStep (SMPL-X Neutral (Clothed), procedural, not a capture)
{
  const vStatus = () => ev("JSON.stringify(window.salsaDancerAlign.status())").then(JSON.parse);
  const vFps = () => ev("JSON.stringify(window.salsaFootprintsScreen())").then(JSON.parse);
  await ev("localStorage.removeItem('salsa-studio.capture-dancer-alignment.v1')");
  await setControl("capture-model", "smplx-clothed");
  await setControl("capture-figure", "BasicStep");
  let v0 = await vStatus();
  for (let i = 0; i < 60 && !(v0.videoDriven && Number.isFinite(v0.leader.hipX)); i++) { await sleep(200); v0 = await vStatus(); }
  await clickSel("button.edit-toggle");
  await sleep(400);
  const bar = await ev("JSON.stringify((() => { const b = document.getElementById('edit-align-bar'); const t = document.getElementById('edit-align-toggle'); return { bar: b && b.style.display !== 'none', text: t && t.textContent }; })())").then(JSON.parse);
  v0 = await vStatus();
  check(v0.videoDriven && v0.supported && !v0.captureActive && bar.bar && /Aus/.test(bar.text) && v0.gizmoOn === false && v0.visible === false,
    "video-driven BasicStep Edit mode: 'Figur verschieben' toggle shown, default OFF, no gizmo (" + bar.text + ")");
  await clickSel("#edit-align-toggle");
  await sleep(400);
  const v1 = await vStatus();
  const gL = v1.gizmos.find((g) => g.dancer === "Leader"), gF = v1.gizmos.find((g) => g.dancer === "Follower");
  check(v1.visible && gL && gF && gL.arrows.forward && gF.arrows.right, "video-driven BasicStep: toggle ON shows Leader/Follower floor rings + 4 arrows");
  const fpA = (await vFps()).filter((f) => f.dancer === "Leader");
  await ev("(() => { const cv = document.querySelector('#app canvas');" +
    " cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 9, clientX: " + gL.arrows.forward.x + ", clientY: " + gL.arrows.forward.y + " }));" +
    " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 9, clientX: " + gL.arrows.forward.x + ", clientY: " + gL.arrows.forward.y + " })); })()");
  await sleep(400);
  const v2 = await vStatus();
  const fpB = (await vFps()).filter((f) => f.dancer === "Leader");
  const step = Math.hypot(v2.leader.dx, v2.leader.dz);
  const hipOk = Math.hypot((v2.leader.hipX - v1.leader.hipX) - v2.leader.dx, (v2.leader.hipZ - v1.leader.hipZ) - v2.leader.dz) < 0.003;
  const fpOk = fpA.length > 0 && fpA.length === fpB.length && fpA.every((f, i) => Math.hypot((fpB[i].wx - f.wx) - v2.leader.dx, (fpB[i].wz - f.wz) - v2.leader.dz) < 0.003);
  const folOk = v2.follower.dx === 0 && v2.follower.dz === 0 && Math.hypot(v2.follower.hipX - v1.follower.hipX, v2.follower.hipZ - v1.follower.hipZ) < 0.003;
  check(Math.abs(step - 0.05) < 0.003 && hipOk && fpOk && folOk,
    "video-driven BasicStep: Leader Forward arrow moves the SMPL-X Leader + all " + fpB.length + " Leader footprints 5.0 cm in lockstep (Follower untouched)");
  const stored = await ev("localStorage.getItem('salsa-studio.capture-dancer-alignment.v1') || ''");
  check(/BasicStep \(video-driven\)/.test(stored), "video-driven BasicStep alignment stored under its own key");
  await clickSel("#edit-align-reset-both");
  const v3 = await vStatus();
  check(v3.leader.dx === 0 && v3.leader.dz === 0 && Math.hypot(v3.leader.hipX - v1.leader.hipX, v3.leader.hipZ - v1.leader.hipZ) < 0.003,
    "video-driven BasicStep: Reset Both puts the Leader back");
  await clickSel("button.edit-toggle");
  await sleep(200);
}

// 4. back to the mannequins
await setControl("capture-model", "mannequin");
await sleep(500);
s = await studio();
check(s.capture.model === "mannequin" && s.capture.visible === false && s.leaderShown && s.followerShown, "back to Mannequin: mannequins shown, GLB hidden");
await sleep(300);
check(errors.length === 0, "zero console errors in all runs" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
chrome.close();
console.log(failures.length ? failures.length + " check(s) failed" : "all studio capture checks passed (" + present.map((m) => m.id).join(", ") + ")");
process.exit(failures.length ? 1 : 0);
