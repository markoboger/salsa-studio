// Headless check of the SMPL-X Neutral (DSL) body in the main Salsa Studio viewer (no dependencies; Node 22+).
// Muted Chromium (?silent=1) opens the viewer, switches Body to "SMPL-X Neutral (DSL)" and drives the procedural DSL
// figures of the figure dropdown on the SMPL-X skinned dancers: bones and roots animate over counts 1-8 without NaNs,
// poses differ between counts and figures, bodies stand upright on the floor, partners keep a sensible distance,
// mannequins are hidden, the transport plays, and the console stays clean. The same for "SMPL-X Neutral (Clothed)"
// (salsa_basic_gvhmr_smplx_clothed.glb, several skinned meshes per dancer with their own PBR materials) when the GLB is
// on disk; without it, choosing Clothed must fail gracefully (status "missing", no crash, no console error).
// Usage: node scripts/studio-smplx-dsl-check.mjs [viewerUrl] [screenshotDir]   (viewer: npx vite --port 5175 --host 127.0.0.1)
import { writeFileSync, mkdirSync, existsSync } from "node:fs";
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
const chrome = await launchMutedChrome({ port: 9363, width: 1440, height: 900 });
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
const frame = () => sleep(120);
async function setControl(sel, value) {
  await ev("(() => { const e = document.querySelector(" + JSON.stringify(sel) + "); e.value = " + JSON.stringify(value) +
    "; e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); })()");
  await sleep(200);
}
async function screenshot(name) {
  if (!shots) return;
  mkdirSync(shots, { recursive: true });
  const r = await chrome.send("Page.captureScreenshot", { format: "png" });
  writeFileSync(shots + "/" + name, Buffer.from(r.result.data, "base64"));
  console.log("     screenshot " + shots + "/" + name);
}
const finite = (a) => a.every((v) => Number.isFinite(v));
const same = (a, b, eps = 1e-5) => a.length === b.length && a.every((v, i) => Math.abs(v - b[i]) < eps);


const clothedOnDisk = existsSync(new URL("../public/mocap/salsa_basic_gvhmr_smplx_clothed.glb", import.meta.url));
const figureSel = "select:has(option[value='Guapea'])";
const allMetrics = {};

async function checkBody(model, clothed) {
  const tag = clothed ? "Clothed" : "DSL";
  await setControl("#capture-model", model);
  let s;
  for (let i = 0; i < 200; i++) { await sleep(200); s = await studio(); if (s.smplxDsl.state === "ready" || s.smplxDsl.state === "missing") break; }
  await sleep(400);
  s = await studio();
  check(s.smplxDsl.state === "ready" && s.smplxDsl.visible && !s.smplxDsl.error, tag + ": SMPL-X GLB loaded for the DSL [" + s.smplxDsl.asset + "]" + (s.smplxDsl.error ? " " + s.smplxDsl.error : ""));
  if (s.smplxDsl.state !== "ready") return;
  check(!s.leaderShown && !s.followerShown, tag + ": mannequins hidden");
  check(s.capture.model === model && !s.capture.active && s.capture.visible === false, tag + ": procedural mode: no capture GLB, capture clock idle");
  check(clothed ? s.capture.videoWall.visible : !s.capture.videoWall.visible, tag + (clothed ? ": video wall on by default behind the clothed dancers" : ": no video wall by default (switchable)"));
  const rig = await json("window.salsaStudioSmplx.rig()");
  const dancers = ["Leader", "Follower"];
  check(dancers.every((d) => rig[d]?.bones === 55 && rig[d].vertices === 10475 && rig[d].skinned && rig[d].visible && !rig[d].frustumCulled),
    tag + ": two visible SkinnedMesh dancers: " + dancers.map((d) => d + " " + rig[d].meshes + " mesh(es) [" + rig[d].meshNames.join(", ") + "], body " + rig[d].vertices + " verts / " + rig[d].bones + " bones").join("; "));
  if (clothed) {
    check(dancers.every((d) => rig[d].meshes > 1 && rig[d].skeletonBones.every((n) => n >= 55)), "Clothed: body + clothing meshes per dancer on the 55-bone skeleton (" + dancers.map((d) => rig[d].skeletonBones.join("/")).join(", ") + " bones per skin)");
    const mats = dancers.flatMap((d) => rig[d].materials.map((m) => ({ d, ...m })));
    console.log("     materials: " + mats.map((m) => m.d[0] + ":" + (m.name || "?") + " " + m.kind + " #" + m.color.toString(16).padStart(6, "0") + (m.map ? " +map" : "")).join(", "));
    check(!rig.Leader.tinted && !s.smplxDsl.tinted, "Clothed: GLB materials kept (no mannequin tint)");
    check(mats.every((m) => m.color !== 0x3b7be0 && m.color !== 0xe2555f) && mats.every((m) => /MeshStandardMaterial|MeshPhysicalMaterial/.test(m.kind)),
      "Clothed: PBR materials intact, none tinted blue/red");
    check(new Set(mats.map((m) => m.color + ":" + m.name)).size >= 3, "Clothed: distinct clothing materials (" + new Set(mats.map((m) => m.name)).size + " names)");
  } else check(rig.Leader.color !== rig.Follower.color && rig.Leader.tinted, "leader and follower tinted differently (#" + rig.Leader.color.toString(16) + " / #" + rig.Follower.color.toString(16) + ")");

  const figures = await json("[...document.querySelector(\"" + figureSel + "\").options].map(o => o.value)");
  console.log("     figure dropdown: " + figures.join(", "));
  const chosen = ["BasicStep", ...figures.filter((f) => f !== "BasicStep")].slice(0, clothed ? 3 : 4);
  const byFigure = {};
  const metrics = [];
  for (const fig of chosen) {
    await setControl(figureSel, fig);
    await sleep(400);
    s = await studio();
    check(s.figure === fig, tag + ": figure " + fig + " selected (shown: " + s.figure + ")");
    check(s.smplxDsl.videoDrivenRetarget === (fig === "BasicStep"), tag + " " + fig + ": " + (fig === "BasicStep" ? "video-driven retarget (VideoBasicStep) active" : "SmplxRetarget (no video-driven retarget)") + " [videoDrivenRetarget " + s.smplxDsl.videoDrivenRetarget + "]");
    const poses = [];
    let minFoot = Infinity, maxFoot = -Infinity, hMin = Infinity, hMax = 0, dMin = Infinity, dMax = 0, nan = 0;
    const hipsX = { Leader: [], Follower: [] };
    for (let c = 0; c < 8; c++) {
      await ev("window.salsaStudioSmplx.seek(" + (c + 0.5) + ")");
      await frame(); await frame();
      const p = await json("window.salsaStudioSmplx.pose()");
      const b = await json("window.salsaStudioSmplx.bounds()");
      if (!finite(p) || !finite([...b.Leader.min, ...b.Leader.max, ...b.Follower.min, ...b.Follower.max])) nan++;
      poses.push(p);
      for (const d of dancers) {
        minFoot = Math.min(minFoot, b[d].min[1]); maxFoot = Math.max(maxFoot, b[d].min[1]);
        hMin = Math.min(hMin, b[d].height); hMax = Math.max(hMax, b[d].height);
      }
      for (const d of dancers) hipsX[d].push(b[d].hips);
      const dist = Math.hypot(b.Leader.hips[0] - b.Follower.hips[0], b.Leader.hips[2] - b.Follower.hips[2]);
      dMin = Math.min(dMin, dist); dMax = Math.max(dMax, dist);
    }
    byFigure[fig] = poses;
    const m = { fig, minFoot, maxFoot, hMin, hMax, dMin, dMax };
    metrics.push(m);
    check(nan === 0, tag + " " + fig + ": no NaN in bones, roots or bounds over counts 1-8");
    const changes = poses.slice(1).filter((p, i) => !same(p, poses[i])).length;
    check(changes >= 4, tag + " " + fig + ": the SMPL-X pose changes on " + changes + " of 7 count transitions");
    check(hMin > 1.5 && hMax < 1.95, tag + " " + fig + ": upright bodies, height " + hMin.toFixed(3) + "-" + hMax.toFixed(3) + " m");
    check(minFoot > -0.02 && maxFoot < (clothed ? 0.05 : 0.03), tag + " " + fig + ": lowest point at y = " + minFoot.toFixed(3) + " .. " + maxFoot.toFixed(3) + " m (floor contact, no sinking or floating)");
    check(dMin > 0.15 && dMax < 1.2, tag + " " + fig + ": partner hip distance " + dMin.toFixed(2) + "-" + dMax.toFixed(2) + " m");
    check((await studio()).smplxDsl.finite, tag + " " + fig + ": retargeted poses finite");
    if (fig === "BasicStep") {
      const sway = dancers.map((d) => { const h = hipsX[d]; const cx = h.reduce((a, p) => a + p[0], 0) / h.length, cz = h.reduce((a, p) => a + p[2], 0) / h.length;
        return Math.max(...h.map((p) => Math.hypot(p[0] - cx, p[2] - cz))); });
      check(sway.every((v) => v > 0.02 && v < 0.4), tag + " BasicStep (video-driven): real hip motion over counts 1-8, max horizontal hip excursion " + sway.map((v) => (v * 100).toFixed(1) + " cm").join(" / "));
    }
    const prefix = clothed ? "studio-smplx-clothed" : "studio-smplx-dsl";
    if (fig === "BasicStep") { await ev("window.salsaStudioSmplx.seek(0.5)"); await sleep(300); await screenshot(clothed ? "studio-smplx-clothed.png" : "studio-smplx-dsl-basic.png"); }
    else if (fig === chosen[1]) { await ev("window.salsaStudioSmplx.seek(4.5)"); await sleep(300); await screenshot(prefix + "-" + fig.toLowerCase() + ".png"); }
  }
  for (let i = 1; i < chosen.length; i++)
    check(byFigure[chosen[i]].some((p, c) => !same(p, byFigure.BasicStep[c])), tag + ": " + chosen[i] + " differs from BasicStep on the SMPL-X body");
  allMetrics[tag] = metrics;
}

await chrome.open(viewer);
let s;
for (let i = 0; i < 150; i++) { await sleep(200); s = await studio().catch(() => null); if (s && s.frames > 5) break; }
check(s && s.frames > 5 && s.capture.model === "mannequin", "viewer opens with the mannequins");
const optionLabel = (v) => ev("[...document.getElementById('capture-model').options].find(o => o.value === '" + v + "')?.textContent");
const label = await optionLabel("smplx-dsl");
check(label === "SMPL-X Neutral (DSL)", "Body offers '" + label + "' next to '" + (await optionLabel("smplx")) + "'");
check((await optionLabel("smplx-clothed")) === "SMPL-X Neutral (Clothed)", "Body offers 'SMPL-X Neutral (Clothed)'");
await checkBody("smplx-dsl", false);

// transport: Play drives the SMPL-X dancers, BPM and Pause keep working
await setControl(figureSel, "BasicStep");
await ev("document.querySelector('button.count').click()");
await sleep(600);
const a = await json("window.salsaStudioSmplx.pose()");
await sleep(700);
const b = await json("window.salsaStudioSmplx.pose()");
s = await studio();
check(s.playing && !same(a, b), "Play animates the SMPL-X dancers (beat " + s.beat.toFixed(2) + ")");
await ev("[...document.querySelectorAll('.transport .tempo button')].find(b => b.textContent === '140').click()");
await sleep(500);
check((await studio()).capture.bpm === 140 && (await studio()).playing, "BPM preset 140 while playing");
await ev("document.querySelector('button.count').click()");
await sleep(300);
check(!(await studio()).playing, "Pause");
await ev("document.querySelector('.transport .beats button[data-count=\"5\"]').click()");
await sleep(400);
s = await studio();
check(s.count === 5, "beat button 5 -> count " + s.count);

if (clothedOnDisk) {
  await checkBody("smplx-clothed", true);
  s = await studio();
  check(!s.smplxDsl.visible || s.capture.model === "smplx-clothed", "only one SMPL-X stage visible");
  const st = await json("window.salsaStudioSmplx.stages()");
  check(st.clothed.visible && !st.neutral.visible, "Clothed shown, neutral SMPL-X hidden");
  // play on the clothed bodies
  await ev("document.querySelector('button.count').click()");
  await sleep(600);
  const c1 = await json("window.salsaStudioSmplx.pose()");
  await sleep(700);
  const c2 = await json("window.salsaStudioSmplx.pose()");
  check((await studio()).playing && !same(c1, c2), "Clothed: Play animates the clothed dancers");
  await ev("document.querySelector('button.count').click()");
  await sleep(300);
} else {
  console.log("     " + "salsa_basic_gvhmr_smplx_clothed.glb not on disk yet: checking the graceful fallback");
  await setControl("#capture-model", "smplx-clothed");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.smplxDsl.state === "ready" || s.smplxDsl.state === "missing") break; }
  s = await studio();
  check(s.smplxDsl.state === "missing" && s.frames > 0, "Clothed GLB missing: status 'missing' (" + s.smplxDsl.error.slice(0, 80) + "), viewer keeps running");
}

// the Figure menu in the capture bar: lists ONLY video-linked figures; non-video DSL figures stay in the upper Salsa Studio menu
{
  const pickMenu = (name) => setControl("#capture-figure", name);
  let s = await studio();
  const opts = s.figureMenu.options;
  const expectedVideo = ["BasicStep", "Crossbody Lead", "Spot Turn", "She Goes, He Goes, She Goes", "Behind-the-Back Hand Change, Spot Turn", "Inside Turn"];
  check(JSON.stringify(opts) === JSON.stringify(expectedVideo) &&
    ["Koordination", "Cucaracha", "Guapea"].every((f) => !opts.includes(f)) && !s.figureMenu.disabled,
    "Figure menu lists ONLY video-linked figures: " + opts.join(", "));
  const startModel = clothedOnDisk ? "smplx-clothed" : "smplx-dsl";
  await setControl("#capture-model", startModel); await sleep(500);
  await setControl(figureSel, "Guapea"); await sleep(400);
  s = await studio();
  const top = await ev("document.querySelector(\"" + figureSel + "\").value");
  check(s.capture.model === startModel && s.figure === "Guapea" && s.activeFigure === "Guapea" && s.figureMenu.value === "" && top === "Guapea",
    "Upper menu -> Guapea on " + startModel + " (body kept, top bar shows " + top + ", video Figure menu blank)");
  await setControl(figureSel, "Cucaracha"); await sleep(400);
  s = await studio();
  check(s.figureMenu.value === "" && s.activeFigure === "Cucaracha", "Upper menu -> Cucaracha: activeFigure=" + s.activeFigure + ", video Figure menu blank");
  await setControl("#capture-model", "smplx-dsl"); await sleep(400);
  await setControl(figureSel, "Koordination"); await sleep(400);
  s = await studio();
  check(s.capture.model === "smplx-dsl" && s.figure === "Koordination", "Upper menu on SMPL-X Neutral (DSL): body kept, Koordination shown");
  await setControl("#capture-model", "mannequin"); await sleep(400);
  await pickMenu("BasicStep"); await sleep(400);
  s = await studio();
  check(s.capture.model === "mannequin" && s.figure === "BasicStep" && s.leaderShown, "Figure menu on Mannequin: body kept, BasicStep shown");
  await setControl("#capture-model", "gvhmr");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.capture.state === "ready") break; }
  check(s.capture.active, "GVHMR capture active");
  await pickMenu("BasicStep");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.smplxDsl.state === "ready" || s.smplxDsl.state === "missing") break; }
  await sleep(300); s = await studio();
  check(s.capture.model === "smplx-clothed" && !s.capture.active && s.figure === "BasicStep" && s.figureMenu.value === "BasicStep" &&
    (!clothedOnDisk || (s.smplxDsl.visible && s.smplxDsl.state === "ready")),
    "Figure menu BasicStep from GVHMR capture -> body switches to SMPL-X Neutral (Clothed) showing BasicStep (" + s.capture.model + ", " + s.smplxDsl.state + ")");
  await ev("window.salsaStudioSmplx.seek(4.5)"); await sleep(300);
  const p1 = await json("window.salsaStudioSmplx.pose()");
  await ev("window.salsaStudioSmplx.seek(1.5)"); await sleep(300);
  const p2 = await json("window.salsaStudioSmplx.pose()");
  check(!clothedOnDisk || (finite(p1) && !same(p1, p2)), "BasicStep animates on the clothed dancers after the switch");
  await ev("window.salsaStudioSmplx.seek(0.5)"); await sleep(300);
  if (clothedOnDisk) await screenshot("studio-smplx-clothed.png");
}
// the captured Crossbody Lead from the Figure menu: clothed capture GLB, 379 frames, its own video wall and music
{
  const pickMenu = (name) => setControl("#capture-figure", name);
  const cbOnDisk = existsSync(new URL("../public/mocap/salsa_crossbody_lead_gvhmr_smplx_clothed.glb", import.meta.url));
  check(cbOnDisk, "Crossbody Lead clothed GLB on disk");
  await setControl("#capture-model", "smplx-clothed"); await sleep(400);
  await pickMenu("Crossbody Lead");
  let s;
  for (let i = 0; i < 150; i++) { await sleep(200); s = await studio(); const w = s.capture.videoWall; if (s.capture.state === "ready" && w.readyState >= 2 && /crossbody/.test(w.src) && w.audioReady) break; }
  await sleep(300); s = await studio();
  const c = s.capture, w = c.videoWall;
  check(c.model === "smplx-clothed-capture" && c.take === "crossbody-lead" && c.active && c.visible && c.state === "ready" &&
    /salsa_crossbody_lead_gvhmr_smplx_clothed\.glb$/.test(c.asset),
    "Figure menu -> Crossbody Lead: clothed capture " + c.asset + " (" + c.model + ", " + c.state + ")");
  check(c.clipFrames === 379 && Math.abs(c.clipDuration - 12.6126) < 1e-3 && c.firstCountAt === 1.074 && c.secondsPerCount === 0.3152,
    "Crossbody Lead clip: " + c.clipFrames + " frames, " + (+c.clipDuration).toFixed(4) + " s, count 1 at " + c.firstCountAt + " s, " + c.secondsPerCount + " s per count");
  check(s.activeFigure === "Crossbody Lead" && s.figureMenu.value === "Crossbody Lead" && s.figure === "Crossbody Lead", "activeFigure / Figure menu / shown figure: " + s.activeFigure + " / " + s.figureMenu.value + " / " + s.figure);
  check(w.visible && /salsa_crossbody_lead_gvhmr_video\.mp4$/.test(w.src) && w.frames === 379 && w.take === "crossbody-lead" && w.videoWidth === 1280 && Math.abs(w.duration - 379 / 30) < 0.05,
    "video wall shows " + w.src.replace(/^.*\//, "") + " (" + w.frames + " frames, " + (+w.duration).toFixed(3) + " s)");
  check(w.audioReady && /salsa_crossbody_lead_gvhmr_audio\.m4a$/.test(w.audioUrl), "music: " + w.audioUrl.replace(/^.*\//, ""));
  const rig = await json("window.salsaStudioCapture.rig()");
  check(["Leader", "Follower"].every((d) => rig[d] && rig[d].animatedBones >= 22), "clothed capture dancers animated: " + Object.entries(rig).map(([d, r]) => d + " " + r.animatedBones + "/" + r.bones + " bones").join(", "));
  check(/^190 BPM$/.test(await ev("document.getElementById('capture-bpm-video').textContent")), "tempo button shows the take's tempo: " + (await ev("document.getElementById('capture-bpm-video').textContent")));
  const cbRanges = await json("[...document.querySelectorAll('#capture-range option')].map(o => o.value)");
  check(cbRanges.join(",") === "1-32,1-8,9-16,17-24,25-32,custom" && c.range === "1-32" && c.from === 1 && c.to === 32 && c.playedFrom === 1 && c.playedTo === 32 && c.clipBar === 1,
    "Crossbody Lead full-clip default (" + cbRanges.join(",") + "): " + c.range + " (from=" + c.from + ", to=" + c.to + ", clipBar=" + c.clipBar + ")");
  await setControl("#capture-from", "1");
  await setControl("#capture-to", "24");
  await ev("salsaStudioCapture.seek(23)"); await frame(2);
  const cbCustom = await json("salsaStudioCapture.status()");
  check(cbCustom.range === "custom" && cbCustom.from === 1 && cbCustom.to === 24 && cbCustom.playedFrom === 1 && cbCustom.playedTo === 24 && cbCustom.clipBar === 3 && cbCustom.count === 8,
    "Crossbody Lead custom From=1 To=24 applies (range=" + cbCustom.range + ", played=" + cbCustom.playedFrom + "-" + cbCustom.playedTo + ", clipBar@23=" + cbCustom.clipBar + ")");
  await setControl("#capture-range", "1-32");
  // frames on the count grid, up to bar 4 (beyond the Basic Step's 340 frames)
  const poses = [];
  for (const [bar, p] of [[1, 0], [1, 4.5], [4, 0], [4, 7.5]]) {
    await selectBar(bar);
    await ev("window.salsaStudioCapture.seek(" + p + ")");
    let st;
    for (let i = 0; i < 40; i++) { await sleep(60); st = await studio(); if (!st.capture.videoWall.seeking && st.capture.videoWall.inSync) break; }
    await sleep(150); st = await studio();
    const want = Math.round((1.074 + (8 * (bar - 1) + p) * 0.3152) * 30000 / 1001);
    const vw = st.capture.videoWall;
    poses.push(await json("window.salsaStudioCapture.pose()"));
    check(st.capture.frame === want && vw.targetFrame === want && vw.inSync && Math.abs(vw.presentedTime - vw.currentTime) < 1 / 30,
      "bar " + bar + " position " + p + ": clip frame " + st.capture.frame + " (want " + want + "), video frame " + vw.shownFrame + " presented " + (+vw.presentedTime).toFixed(4) + " s");
  }
  check(poses.every((p) => finite(p)) && poses.slice(1).every((p, i) => !same(p, poses[i])), "Crossbody Lead pose changes across the counts, no NaN");
  await selectBar(1);
  await ev("window.salsaStudioCapture.seek(4.5)"); await sleep(500);
  await screenshot("studio-crossbody-lead.png");
  // play at 138 and at the video tempo: wall in sync, music at bpm / 190.4
  await ev("document.getElementById('capture-bpm-entry').click()"); await sleep(200);
  await ev("document.querySelector('button.count').click()"); await sleep(600);
  for (const label of ["138", "Video 190"]) {
    if (label !== "138") { await ev("document.getElementById('capture-bpm-video').click()"); await sleep(500); }
    const errs = [], drift = []; let prevT = -1, wraps = 0;
    for (let i = 0; i < 14; i++) { await sleep(100); const x = (await studio()).capture.videoWall;
      if (x.targetFrame < prevT - 2) wraps++; else errs.push(Math.abs(x.shownFrame - x.targetFrame)); prevT = x.targetFrame; drift.push(x.audioDriftSeconds); }
    const st = await studio(); const x = st.capture.videoWall;
    errs.sort((a, b) => a - b); drift.sort((a, b) => a - b);
    check(st.playing && errs[Math.floor(errs.length / 2)] <= 1 && errs[errs.length - 1] <= 3 && x.audioPlaying && drift[Math.floor(drift.length / 2)] < 0.08 &&
      Math.abs(x.audioPlaybackRate - Math.min(2, st.capture.bpm / (60 / 0.3152))) < 1e-3,
      "Crossbody Lead playing at " + st.capture.bpm.toFixed(1) + " bpm: video frame error median " + errs[Math.floor(errs.length / 2)] + ", max " + errs[errs.length - 1] +
      ", music rate " + x.audioPlaybackRate.toFixed(3) + ", drift median " + (drift[Math.floor(drift.length / 2)] * 1000).toFixed(0) + " ms");
  }
  await ev("document.querySelector('button.count').click()"); await sleep(300);
  // the plain SMPL-X capture keeps the take (raw GLB)
  await setControl("#capture-model", "smplx");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await studio(); if (s.capture.state === "ready" && /crossbody/.test(s.capture.asset)) break; }
  check(s.capture.take === "crossbody-lead" && /salsa_crossbody_lead_gvhmr_smplx\.glb$/.test(s.capture.asset) && s.activeFigure === "Crossbody Lead",
    "SMPL-X Neutral (Capture) keeps the Crossbody Lead: " + s.capture.asset);
  // GVHMR has no Crossbody Lead: back to the Basic Step
  await setControl("#capture-model", "gvhmr"); await sleep(600);
  s = await studio();
  check(s.capture.take === "basic" && /salsa_basic_gvhmr_video\.mp4$/.test(s.capture.videoWall.src) && s.activeFigure !== "Crossbody Lead", "GVHMR 52-bone: Basic Step take and video again");
  // BasicStep from the Figure menu after the Crossbody Lead: clothed DSL dancers, Basic Step wall and music, video-driven
  await setControl("#capture-model", "smplx-clothed-capture"); await sleep(300);
  await pickMenu("Crossbody Lead"); await sleep(800);
  await pickMenu("BasicStep");
  for (let i = 0; i < 60; i++) { await sleep(200); s = await studio(); if (s.smplxDsl.state === "ready" && /salsa_basic_gvhmr_video/.test(s.capture.videoWall.src) && s.capture.videoWall.readyState >= 2) break; }
  await ev("window.salsaStudioSmplx.seek(2.5)"); await sleep(400);
  s = await studio();
  check(s.capture.model === "smplx-clothed" && s.capture.take === "basic" && s.activeFigure === "BasicStep" && s.figureMenu.value === "BasicStep" &&
    /salsa_basic_gvhmr_video\.mp4$/.test(s.capture.videoWall.src) && /salsa_basic_gvhmr_audio\.m4a$/.test(s.capture.videoWall.audioUrl) && s.capture.videoWall.frames === 340,
    "Figure menu -> BasicStep: SMPL-X Neutral (Clothed), Basic Step wall " + s.capture.videoWall.src.replace(/^.*\//, "") + " + music " + s.capture.videoWall.audioUrl.replace(/^.*\//, ""));
  check(s.smplxDsl.videoDrivenRetarget && s.smplxDsl.finite, "BasicStep on SMPL-X Neutral (Clothed) runs the video-driven retarget");
  const b = await json("window.salsaStudioSmplx.bounds()");
  check(["Leader", "Follower"].every((d) => b[d].min[1] > -0.03 && b[d].min[1] < 0.06 && b[d].height > 1.5), "video-driven BasicStep grounded: lowest point " + ["Leader", "Follower"].map((d) => b[d].min[1].toFixed(3)).join(" / ") + " m");
}

// foot markers (footprints) under the rendered soles: video-driven BasicStep on SMPL-X Neutral (DSL / Clothed) and the
// Crossbody Lead capture on SMPL-X Neutral (Clothed, Capture) / (Capture)
{
  const prints = () => json("window.salsaFootprintsScreen()");
  const soles = (p) => json("window.salsaStudioFootMarkers.soles(" + p + ")");
  const source = () => ev("window.salsaStudioFootMarkers.source()");
  const pickMenu = (name) => setControl("#capture-figure", name);
  // every footprint lies on the sole of its own foot at its landing beat
  async function markerFit(tag, beats) {
    let worst = 0, n = 0, worstSole = 0, dancers = new Set(), bad = 0;
    for (const beat of beats) {
      await ev((tag.startsWith("Crossbody") ? "window.salsaStudioCapture.seek(" : "window.salsaStudioSmplx.seek(") + beat + ")");
      await sleep(350);
      const ps = await prints();
      if (!ps.length) bad++;
      for (const p of ps) {
        dancers.add(p.dancer);
        const s = (await soles(p.beats[0])).find((q) => q.dancer === p.dancer && q.foot === p.foot);
        if (!s) { bad++; continue; }
        worst = Math.max(worst, Math.hypot(p.wx - s.wx, p.wz - s.wz));
        worstSole = Math.max(worstSole, Math.abs(s.soleY));
        n++;
        if (!Number.isFinite(p.x) || !Number.isFinite(p.y)) bad++;
      }
    }
    check(bad === 0 && n > 0 && dancers.size === 2 && worst < 0.005,
      tag + ": " + n + " foot markers over beats " + beats.join("/") + ", both dancers, max marker-to-sole distance " + (worst * 100).toFixed(2) + " cm");
    check(worstSole < 0.06, tag + ": soles of the marked feet on the floor (max |sole height| " + (worstSole * 100).toFixed(1) + " cm)");
  }
  for (const model of ["smplx-dsl", "smplx-clothed"]) {
    await setControl("#capture-model", model); await sleep(400);
    await pickMenu("BasicStep"); await sleep(600);
    check((await source()) === "video-basic-step", model + " BasicStep: foot markers from the video-driven motion (" + (await source()) + ")");
    await markerFit(model + " video-driven BasicStep", [0.5, 2.5, 4.5, 6.5]);
    await ev("window.salsaStudioSmplx.seek(2.5)"); await sleep(300);
    await screenshot(model === "smplx-clothed" ? "studio-foot-markers-video-basic-clothed.png" : "studio-foot-markers-video-basic-dsl.png");
    // the markers differ from the DSL grid: compare with the mannequin's own BasicStep footprints
    const vd = await prints();
    await setControl(figureSel, "Koordination"); await sleep(500);
    check((await source()) === "dsl" && (await prints()).length > 0, model + " Koordination: normal DSL foot markers (" + (await prints()).length + ")");
    await pickMenu("BasicStep"); await sleep(500);
    check(vd.length > 0, model + " BasicStep: foot markers visible (" + vd.length + ")");
  }
  // mannequin BasicStep: the DSL footprints, unchanged
  await setControl("#capture-model", "mannequin"); await sleep(400);
  await ev("window.salsaStudioSmplx.seek(2.5)"); await sleep(300);
  const man = await prints();
  check((await source()) === "dsl" && man.length > 0, "Mannequin BasicStep: DSL foot markers unchanged (" + man.length + ")");
  await setControl("#capture-model", "smplx-clothed"); await sleep(400);
  await ev("window.salsaStudioSmplx.seek(2.5)"); await sleep(300);
  const vdm = await prints();
  const moved = vdm.filter((p) => { const m = man.find((q) => q.label === p.label && q.dancer === p.dancer); return m && Math.hypot(m.wx - p.wx, m.wz - p.wz) > 0.03; }).length;
  check(moved > 0, "video-driven BasicStep markers moved off the DSL grid onto the video feet (" + moved + " of " + vdm.length + " differ by > 3 cm from the mannequin's)");

  // Crossbody Lead
  for (const model of ["smplx-clothed-capture", "smplx"]) {
    await pickMenu("Crossbody Lead");
    if (model === "smplx") await setControl("#capture-model", "smplx");
    let s;
    for (let i = 0; i < 150; i++) { await sleep(200); s = await studio(); if (s.capture.state === "ready" && /crossbody/.test(s.capture.asset)) break; }
    await sleep(500);
    check((await source()) === "crossbody-lead", model + " Crossbody Lead: foot markers from the capture (" + (await source()) + ")");
    await markerFit("Crossbody Lead on " + model, [0.5, 2.5, 4.5, 6.5]);
    // independent reference: centres of the rendered feet (middle of the heel-to-toe extent along ankle -> toe, middle across),
    // computed offline in Blender from the skinned shoe / foot meshes at count 1 and 5 (the footprint is centred on the foot)
    const truth = model === "smplx"
      ? { 0: { "Leader/Left": [-0.3266, 0.1271], "Leader/Right": [-0.1123, -0.1475], "Follower/Left": [-0.4821, -0.2476], "Follower/Right": [-0.7397, -0.0013] },
          4: { "Leader/Left": [0.0701, 0.1532], "Leader/Right": [0.4184, 0.0215], "Follower/Left": [-0.0774, -0.3341], "Follower/Right": [-0.2460, -0.0987] } }
      : { 0: { "Leader/Left": [-0.3298, 0.1291], "Leader/Right": [-0.1157, -0.1492], "Follower/Left": [-0.4848, -0.2480], "Follower/Right": [-0.7431, -0.0012] },
          4: { "Leader/Left": [0.0663, 0.1554], "Leader/Right": [0.4162, 0.0195], "Follower/Left": [-0.0789, -0.3357], "Follower/Right": [-0.2483, -0.0984] } };
    let worst = 0, cnt = 0;
    for (const k of [0, 4]) for (const s2 of await soles(k)) { const t = truth[k][s2.dancer + "/" + s2.foot]; worst = Math.max(worst, Math.hypot(s2.wx - t[0], s2.wz - t[1])); cnt++; }
    check(cnt === 8 && worst < 0.015, "Crossbody Lead on " + model + ": foot centres match the offline skinned-mesh reference at counts 1 and 5 (max " + (worst * 100).toFixed(2) + " cm)");
    await ev("window.salsaStudioCapture.seek(2.5)"); await sleep(400);
    await screenshot(model === "smplx" ? "studio-foot-markers-crossbody-smplx.png" : "studio-foot-markers-crossbody-clothed.png");
  }
  // switching back: DSL figures show their normal markers again
  for (const fig of ["BasicStep", "Koordination", "Cucaracha", "Guapea"]) {
    if (fig === "BasicStep") await pickMenu(fig); else await setControl(figureSel, fig); await sleep(700);
    const s = await studio(); const ps = await prints();
    const want = fig === "BasicStep" ? "video-basic-step" : "dsl";
    check(!s.capture.active && s.activeFigure === fig && (await source()) === want && ps.length > 0 && ps.every((p) => Number.isFinite(p.wx)),
      "Crossbody Lead -> " + fig + ": " + (await source()) + " foot markers (" + ps.length + ")");
  }
}

// back to the mannequins
await setControl("#capture-model", "mannequin");
await sleep(400);
s = await studio();
check(s.leaderShown && s.followerShown && !s.smplxDsl.visible && !s.smplxClothed.visible, "back to Mannequin: mannequins shown, SMPL-X hidden");
check(errors.length === 0, "zero console errors" + (errors.length ? " -> " + errors.slice(0, 3).join(" | ") : ""));
for (const [tag, metrics] of Object.entries(allMetrics))
  console.log("     metrics " + tag + ": " + JSON.stringify(metrics.map((m) => ({ figure: m.fig, height: [+m.hMin.toFixed(3), +m.hMax.toFixed(3)], lowest: [+m.minFoot.toFixed(3), +m.maxFoot.toFixed(3)], partnerHips: [+m.dMin.toFixed(2), +m.dMax.toFixed(2)] }))));
chrome.close();
console.log(failures.length ? failures.length + " check(s) failed" : "all SMPL-X DSL checks passed" + (clothedOnDisk ? " (incl. Clothed)" : " (Clothed GLB not on disk yet)"));
process.exit(failures.length ? 1 : 0);
