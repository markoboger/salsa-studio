// Checks of the motion capture spike with the real GVHMR capture (no dependencies; Node 22+).
//   1. asset: the GLB in web/public/mocap matches what the DSL says about the clip (CapturedFigures.basicStepGvhmrClip)
//   2. viewer: headless, muted Chromium (?silent=1) opens mocap.html: GLB, both 52-bone rigs, DSL controls, HUD,
//      count clock and audio scheduling locked to the same CapturePlayback, zero console errors
// Usage: node scripts/mocap-gvhmr-check.mjs [viewerUrl] [screenshotDir]   (viewer: npx vite --config vite.mocap.config.js --port 5174)
import { readFileSync, writeFileSync, mkdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { launchMutedChrome } from "./headless.mjs";

const viewer = process.argv[2] || "http://127.0.0.1:5174/mocap.html";
const shots = process.argv[3];
const glbPath = fileURLToPath(new URL("../public/mocap/salsa_basic_gvhmr_capture.glb", import.meta.url));
const failures = [];
const check = (ok, what) => { console.log((ok ? "ok   " : "FAIL ") + what); if (!ok) failures.push(what); };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

// DSL facts (CapturedFigures): measured beat of the GVHMR capture, viewer baseline
const VIDEO_FPS = 30000 / 1001, FRAMES = 340, FIRST = 1.161, SPC = 0.3111, BONES = 52;

// --- 1. asset -------------------------------------------------------------------------------------------------------
const glb = readFileSync(glbPath);
const gltf = JSON.parse(glb.subarray(20, 20 + glb.readUInt32LE(12)).toString("utf8"));
const animations = Object.fromEntries(gltf.animations.map((a) => [a.name, a]));
check(glb.toString("ascii", 0, 4) === "glTF", "GLB header");
check("LeaderCapture" in animations && "FollowerCapture" in animations, "one animation per dancer (LeaderCapture, FollowerCapture)");
for (const a of gltf.animations) {
  const input = gltf.accessors[a.samplers[0].input];
  check(input.count === FRAMES, a.name + ": " + FRAMES + " keys (one per video frame), got " + input.count);
  check(Math.abs(input.max[0] - (FRAMES - 1) / VIDEO_FPS) < 1e-3, a.name + ": duration " + input.max[0].toFixed(4) + " s = 339 / 29.97 (DSL durationSeconds)");
  check(a.channels.length === BONES * 3, a.name + ": " + a.channels.length + " channels = 52 bones x (translation, rotation, scale)");
}
const skins = gltf.skins || [];
check(skins.length === 2 && skins.every((s) => s.joints.length === BONES), "two 52-bone rigs, got " + skins.map((s) => s.joints.length));

// --- 2. viewer --------------------------------------------------------------------------------------------------------
const chrome = await launchMutedChrome({ port: 9361, width: 1280, height: 800 });
const errors = [];
chrome.onEvent((e) => {
  if (e.method === "Runtime.exceptionThrown") errors.push(e.params.exceptionDetails?.exception?.description || e.params.exceptionDetails?.text);
  if (e.method === "Runtime.consoleAPICalled" && (e.params.type === "error" || e.params.type === "assert"))
    errors.push(e.params.args.map((a) => a.value ?? a.description).join(" "));
  if (e.method === "Log.entryAdded" && e.params.entry.level === "error") errors.push(e.params.entry.text + " " + (e.params.entry.url || ""));
});
await chrome.send("Log.enable");
const ev = (expr) => chrome.evaluate(expr);
const status = () => ev("JSON.stringify(window.salsaMocapSpike || null)").then(JSON.parse);
const allErrors = [];
async function openViewer(query) {
  allErrors.push(...errors); errors.length = 0;
  await chrome.open(viewer + query);
  let s;
  for (let i = 0; i < 150; i++) {
    await sleep(200);
    s = await status().catch(() => null);
    if (s && (s.loaded || s.error)) break;
  }
  await sleep(500);
  return await status();
}
async function screenshot(name) {
  if (!shots) return;
  mkdirSync(shots, { recursive: true });
  const r = await chrome.send("Page.captureScreenshot", { format: "png" });
  writeFileSync(shots + "/" + name, Buffer.from(r.result.data, "base64"));
  console.log("     screenshot " + shots + "/" + name);
}
const seek = (p) => ev("window.salsaMocapSpikeTest.seek(" + p + "); JSON.stringify(window.salsaMocapSpikeTest.pose())").then(JSON.parse);
const same = (a, b, eps = 1e-5) => a.length === b.length && a.every((v, i) => Math.abs(v - b[i]) < eps);
async function setControl(id, value) {   // like a user: set the HUD control and fire its events
  await ev("(() => { const e = document.getElementById('" + id + "'); " +
    (typeof value === "boolean" ? "e.checked = " + value + ";" : "e.value = '" + value + "';") +
    " e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); })()");
  await sleep(150);
}
const click = async (id) => { await ev("document.getElementById('" + id + "').click()"); await sleep(150); };

// 2a. loading, defaults, URL compatibility
const cases = [
  { query: "?count=1", clip: "gvhmr", controls: "counts 1-8", shot: "salsa-gvhmr-viewer.png" },
  { query: "", clip: "gvhmr", controls: "counts 1-8" },
  { query: "?clip=gvhmr&from=5&to=8&mirror=1&bpm=160", clip: "gvhmr", controls: "counts 5-8, mirrored" },
  { query: "?clip=gvhmr&bar=2&from=1&to=4&once=1&phase=1", clip: "gvhmr", controls: "counts 1-4, once, phase +1" },
  { query: "?clip=standin", clip: "standin", controls: "counts 1-8" },
];
for (const c of cases) {
  const s = await openViewer(c.query);
  const label = "viewer " + (c.query || "(default)");
  check(s && s.loaded && !s.error, label + ": GLB loaded" + (s?.error ? " (" + s.error + ")" : "") + (s ? " [" + s.asset + "]" : ""));
  check(s?.clip === c.clip && s?.controls === c.controls, label + ": clip " + s?.clip + ", controls '" + s?.controls + "'");
  check(s?.animations?.includes("LeaderCapture") && s.animations.includes("FollowerCapture"), label + ": both animations");
  if (c.clip === "gvhmr") check(s?.dancers?.join() === "Leader,Follower", label + ": both dancers in the scene");
  if (c.query === "") check(s.bpm === 138 && Math.abs(s.sourceBpm - 60 / SPC) < 0.01 && s.playing, "default: plays at 138 bpm (video tempo " + s.sourceBpm.toFixed(1) + ")");
  if (c.query.includes("bpm=160")) check(s.bpm === 160, label + ": bpm=160 from the URL");
  if (c.query === "?count=1") check(s.frame === Math.round(FIRST * VIDEO_FPS) && s.count === 1 && !s.playing, label + ": count 1 held at video frame " + s.frame + " (measured count 1 = " + FIRST + " s)");
  check(errors.length === 0, label + ": no console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
  if (c.shot) await screenshot(c.shot);
}

// 2a'. the SMPL-X / SMPL-H body models (GVHMR motion on skinned SMPL meshes) share the GVHMR beat and the controls
for (const clip of ["smplx", "smplh"]) {
  const s = await openViewer("?clip=" + clip);
  const label = "viewer ?clip=" + clip;
  check(s && s.loaded && !s.error && s.clip === clip, label + ": GLB loaded [" + s?.asset + "]" + (s?.error ? " (" + s.error + ")" : ""));
  check(s?.animations?.includes("LeaderCapture") && s.animations.includes("FollowerCapture"), label + ": both animations");
  check(s?.bpm === 138 && Math.abs(s.sourceBpm - 60 / SPC) < 0.01, label + ": 138 bpm, video tempo " + s?.sourceBpm?.toFixed(1));
  const r = await ev("JSON.stringify(window.salsaMocapSpikeTest.rig())").then(JSON.parse);
  const dancers = Object.keys(r);
  check(dancers.length === 2 && dancers.every((d) => r[d].animatedBones >= 22), label + ": " + dancers.map((d) => d + " " + r[d].animatedBones + "/" + r[d].bones + " bones bound (" + r[d].tracks + " tracks)").join(", "));
  const poses = [];
  for (let p = 0; p < 8; p += 1) poses.push(await seek(p));
  check(poses.every((p, i) => i === 0 || !same(p, poses[i - 1], 1e-4)), label + ": the skinned bodies move on every count");
  const s58 = await openViewer("?clip=" + clip + "&from=5&to=8&bar=2&once=1&phase=0.5&bpm=160");
  await seek(0.5);
  const st58 = await status();
  check(s58.loaded && s58.controls.startsWith("counts 5-8, once") && st58.bar === 2 && st58.count === 6 && s58.bpm === 160,
    label + ": onCounts(5,8) onBar(2) once phase 0.5 at 160 bpm -> '" + s58.controls + "', bar " + st58.bar + ", count " + st58.count);
  check(errors.length === 0, label + ": no console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
}
{ // switching through the HUD clip selector
  await openViewer("?clip=gvhmr");
  for (const clip of ["smplx", "smplh", "standin", "gvhmr"]) {
    await setControl("clip", clip);
    let s;
    for (let i = 0; i < 100; i++) { await sleep(200); s = await status().catch(() => null); if (s && s.clip === clip && (s.loaded || s.error)) break; }
    check(s?.clip === clip && s.loaded && !s.error, "HUD Clip -> " + clip + " loads " + s?.asset);
  }
}

// 2b. both 52-bone rigs are bound to the mixers and move under every count control
let s = await openViewer("?clip=gvhmr");
const rig = await ev("JSON.stringify(window.salsaMocapSpikeTest.rig())").then(JSON.parse);
for (const d of ["Leader", "Follower"])
  check(rig[d]?.bones === BONES && rig[d]?.animatedBones === BONES && rig[d]?.tracks === BONES * 3,
    d + ": " + rig[d]?.bones + " bones, " + rig[d]?.animatedBones + " bound to its AnimationMixer clip (" + rig[d]?.tracks + " tracks)");
const perDancer = (pose) => [pose.slice(0, BONES * 4), pose.slice(BONES * 4 + 3, BONES * 8 + 3)];
// GVHMR exports the fingers in a relaxed pose without finger inference (export.json): their 30 bones are bound to the
// mixer but hold still; every one of the 22 body bones must move.
const FINGER = /Hand(Thumb|Index|Middle|Ring|Pinky)\d/;
const bodyBones = (d) => rig[d].boneNames.map((n, i) => [n, i]).filter(([n]) => !FINGER.test(n));
check(["Leader", "Follower"].every((d) => bodyBones(d).length === 22 && rig[d].boneNames.length - bodyBones(d).length === 30),
  "each rig: 22 body bones + 30 finger bones");
function movingBones(poses) {
  return ["Leader", "Follower"].map((d, di) => {
    const moving = rig[d].boneNames.filter((_, b) => {
      const q = poses.map((p) => perDancer(p)[di].slice(b * 4, b * 4 + 4));
      return q.some((x) => !same(x, q[0], 1e-3));
    });
    return { moving: moving.length, still: bodyBones(d).map(([n]) => n).filter((n) => !moving.includes(n)) };
  });
}
const controls = [
  { name: "onCounts(1, 4)", query: "?clip=gvhmr&from=1&to=4", n: 4, first: 1 },
  { name: "onCounts(5, 8)", query: "?clip=gvhmr&from=5&to=8", n: 4, first: 5 },
  { name: "onBar(2)", query: "?clip=gvhmr&bar=2", n: 8, first: 1, bar: 2 },
  { name: "once", query: "?clip=gvhmr&from=5&to=8&once=1", n: 4, first: 5, once: true },
  { name: "looped", query: "?clip=gvhmr&from=1&to=4", n: 4, first: 1, looped: true },
  { name: "phaseShifted(1)", query: "?clip=gvhmr&from=1&to=8&phase=1", n: 8, first: 1, phase: 1 },
];
for (const c of controls) {
  await openViewer(c.query);
  const poses = [];
  const counts = [], clipTimes = [];
  for (let p = 0; p < c.n; p += 0.5) { poses.push(await seek(p)); const st = await status(); counts.push(st.count); clipTimes.push(st.clipTime); }
  const [lead, fol] = movingBones(poses);
  check(lead.still.length === 0 && fol.still.length === 0, c.name + ": all 22 body bones of both rigs animate over the range (moving: leader " +
    lead.moving + "/52, follower " + fol.moving + "/52" + (lead.still.length + fol.still.length ? "; still: " + lead.still.concat(fol.still).join(",") : "") + ")");
  const expectedCounts = [...Array(c.n * 2).keys()].map((k) => ((Math.floor(k / 2) + (c.phase || 0)) % c.n) + c.first);
  check(JSON.stringify(counts) === JSON.stringify(expectedCounts), c.name + ": counts " + [...new Set(counts)].join("->"));
  const expectedClip0 = FIRST + ((c.bar || 1) - 1) * 8 * SPC + (c.first - 1 + (c.phase || 0)) * SPC;
  check(Math.abs(clipTimes[0] - expectedClip0) < 1e-6, c.name + ": first played pose at clip " + clipTimes[0].toFixed(3) + " s (DSL " + expectedClip0.toFixed(3) + ")");
  if (c.once) {
    const end = await seek(c.n), later = await seek(c.n + 3);
    const st = await status();
    check(same(end, later) && st.count === c.first + c.n - 1, "once: holds the last pose after the range (count " + st.count + ")");
  }
  if (c.looped) check(same(await seek(c.n), await seek(0)), "looped: the pose after the range is the first pose again");
  if (c.phase) {
    const shifted = await seek(0);
    await openViewer("?clip=gvhmr&from=1&to=8");
    check(same(shifted, await seek(c.phase)), "phaseShifted(1): position 0 shows the pose of position 1 without phase");
  }
  if (c.bar) {
    const bar2 = poses[0];
    await openViewer("?clip=gvhmr");
    check(!same(bar2, await seek(0)), "onBar(2): count 1 of bar 2 is a different captured pose than bar 1");
    check((await status()).bar === 1, "onBar(2): bar indicator back to 1 on bar 1");
  }
}
// BPM scaling: same count position, same pose; the clock runs at bpm / 60 counts per second
const posesByBpm = {};
for (const bpm of [110, 138, 160]) {
  await openViewer("?clip=gvhmr&from=5&to=8&bpm=" + bpm);
  posesByBpm[bpm] = await seek(2.5);
  await click("play");
  const a = await ev("[performance.now() / 1000, window.salsaMocapSpikeTest.positionNow()]");
  await sleep(1200);
  const b = await ev("[performance.now() / 1000, window.salsaMocapSpikeTest.positionNow()]");
  const rate = (b[1] - a[1]) / (b[0] - a[0]) * 60;
  check(Math.abs(rate - bpm) < 0.5, bpm + " bpm: the count clock runs at " + rate.toFixed(2) + " counts per minute");
}
check(same(posesByBpm[110], posesByBpm[138]) && same(posesByBpm[138], posesByBpm[160]), "110 / 138 / 160 bpm: identical pose at the same count position");

// 2c. live count transitions while playing
async function sampleCounts(ms) {
  return await ev("new Promise((res) => { const out = []; const t0 = performance.now();" +
    " const tick = () => { out.push(window.salsaMocapSpike.count); if (performance.now() - t0 < " + ms + ") requestAnimationFrame(tick); else res(out); }; tick(); })");
}
const transitions = (xs) => xs.filter((x, i) => i === 0 || x !== xs[i - 1]);
for (const [query, cycle] of [["?clip=gvhmr&bpm=138", [1, 2, 3, 4, 5, 6, 7, 8]], ["?clip=gvhmr&from=5&to=8&bpm=160", [5, 6, 7, 8]]]) {
  await openViewer(query);
  const seq = transitions(await sampleCounts(4000));
  const ok = seq.length > 6 && seq.every((c, i) => i === 0 || c === cycle[(cycle.indexOf(seq[i - 1]) + 1) % cycle.length]);
  check(ok, query + ": count transitions " + seq.slice(0, 14).join("->"));
}

// 2d. HUD controls and audio locked to the same count clock
s = await openViewer("?clip=gvhmr");
check(s.audio.enabled === false, "audio is off until switched on");
await setControl("range", "5-8");
s = await status();
check(s.controls === "counts 5-8" && (await ev("location.search")).includes("from=5&to=8"), "HUD Counts 5-8 -> " + s.controls + ", URL " + (await ev("location.search")));
await setControl("bpm-value", "160");
check((await status()).bpm === 160 && (await ev("location.search")).includes("bpm=160"), "HUD BPM 160");
await click("mirror");
check((await status()).mirrored === true && (await ev("location.search")).includes("mirror=1"), "HUD mirrored");
await click("mirror");
await setControl("bar", "2");
s = await status();
check(s.bar === 2 && (await ev("location.search")).includes("bar=2"), "HUD Bar 2 -> bar indicator " + s.bar);
await setControl("bar", "1");
await click("play"); check((await status()).playing === false, "HUD Pause");
await click("play"); check((await status()).playing === true, "HUD Play");
await click("audio");
for (let i = 0; i < 50 && !(await status()).audio.ready; i++) await sleep(200);
await sleep(2500);
await setControl("bpm-value", "120");     // a tempo change while sound is scheduled
await sleep(2500);
s = await status();
const recent = s.audio.recent;
check(s.audio.enabled && s.audio.ready && s.audio.scheduled > 20, "audio on: " + s.audio.scheduled + " samples scheduled (silent gain " + s.audio.gain + ")");
check(s.audio.gain === 0, "?silent=1: output gain 0");
check(s.audio.lockErrors === 0, "audio beat triggers locked to the animated count (lock errors: " + s.audio.lockErrors + ")");
const voice = recent.filter((e) => e.file.startsWith("count-"));
check(voice.length > 4 && voice.every((e) => e.file === "count-de/count-" + e.count + ".wav" && e.count >= 5 && e.count <= 8),
  "spoken counts follow onCounts(5, 8): " + voice.slice(-8).map((e) => e.count).join(","));
const positions = [...new Set(recent.map((e) => e.position))];
check(positions.every((p, i) => i === 0 || Math.abs(p - positions[i - 1] - 0.5) < 1e-9), "rhythm ticks every eighth without gaps or doubles across the tempo change");
check(recent.some((e) => e.file === "clave.wav") && recent.every((e) => e.step >= 8), "clave of counts 5-8 (steps " + [...new Set(recent.map((e) => e.step))].sort((a, b) => a - b).join(",") + ")");
await screenshot("salsa-gvhmr-viewer-hud.png");
allErrors.push(...errors);
check(allErrors.length === 0, "zero console errors in all runs" + (allErrors.length ? " -> " + allErrors.slice(0, 3).join(" | ") : ""));
chrome.close();
console.log(failures.length ? failures.length + " check(s) failed" : "all mocap GVHMR checks passed");
process.exit(failures.length ? 1 : 0);
