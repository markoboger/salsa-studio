// Headless check of the UI additions of 18 Dec 2026: the "Bar" button before the counts 1-8 (migrated from the Bar
// dropdown), the collapsible bars (Menu, Sound, Video, Steps, Camera) on desktop and on an iPhone viewport, the camera
// bar on the right with all presets including Video, the Both / Leader / Follower buttons for the SMPL-X models, and
// the top view hiding the models. Also screenshots.
// Usage: node scripts/studio-ui-check.mjs [viewerUrl] [screenshotDir]
import { writeFileSync, mkdirSync } from "node:fs";
import { launchMutedChrome } from "./headless.mjs";

const viewer = process.argv[2] || "http://127.0.0.1:5175/";
const shots = process.argv[3];
const failures = [];
const check = (ok, what) => { console.log((ok ? "ok   " : "FAIL ") + what); if (!ok) failures.push(what); };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
if (shots) mkdirSync(shots, { recursive: true });

async function open(port, width, height, mobile) {
  const chrome = await launchMutedChrome({ port, width, height });
  if (mobile) await chrome.send("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: 2, mobile: true });
  await chrome.send("Page.navigate", { url: viewer + (viewer.includes("?") ? "&" : "?") + "silent=1" });
  await sleep(3500);
  const ev = (e) => chrome.evaluate(e);
  const json = (e) => ev("JSON.stringify(" + e + ")").then(JSON.parse);
  const studio = () => json("window.salsaStudio || null");
  const set = async (sel, v) => { await ev("(() => { const e = document.querySelector(" + JSON.stringify(sel) + "); e.value = " + JSON.stringify(v) + "; e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); })()"); await sleep(300); };
  const click = async (sel) => { await ev("document.querySelector(" + JSON.stringify(sel) + ").click()"); await sleep(300); };
  const shot = async (name) => { if (!shots) return; const r = await chrome.send("Page.captureScreenshot", { format: "png" }); writeFileSync(shots + "/" + name, Buffer.from(r.result.data, "base64")); console.log("     screenshot " + shots + "/" + name); };
  const bars = () => json("Object.fromEntries([...document.querySelectorAll('[data-bar]')].map(b => [b.dataset.bar, b.getAttribute('aria-expanded')]))");
  const visible = (sel) => ev("(() => { const e = document.querySelector(" + JSON.stringify(sel) + "); if (!e) return false; const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && getComputedStyle(e).display !== 'none'; })()");
  return { chrome, ev, json, studio, set, click, shot, bars, visible };
}

// ---------- desktop ----------
{
  const c = await open(9421, 1440, 900, false);
  let s = await c.studio();
  check(s && s.frames > 5, "desktop: viewer renders");
  // Bar button
  check(await c.ev("document.getElementById('capture-bar-select') === null"), "Bar dropdown removed from the video / capture bar");
  const order = await c.json("[...document.querySelector('.transport').children].map(e => e.id || e.className || e.tagName)");
  const ib = order.indexOf("bar-button"), ig = order.findIndex((x) => /beats/.test(x));
  check(ib >= 0 && ig === ib + 1, "Bar button sits directly before the counts 1-8 in the bottom bar (" + order.join(", ") + ")");
  check(await c.ev("[...document.querySelectorAll('#capture-bar label .caption')].map(e => e.textContent).join()").then((t) => !t.split(",").includes("Bar")), "rest of the video / capture bar unchanged (no Bar caption)");
  // camera bar on the right
  const cam = await c.json("(() => { const b = document.getElementById('camera-bar'); const r = b.getBoundingClientRect(); return { right: innerWidth - r.right, left: r.left, labels: [...b.querySelectorAll('button.camera-radio')].map(x => x.textContent.trim()), inTop: !!document.querySelector('.panel.topbar .camera-radios') }; })()");
  check(!cam.inTop && cam.right < 40 && cam.left > 720, "camera bar on the right side, not in the top bar (right gap " + cam.right.toFixed(0) + " px)");
  check(cam.labels.join() === "Standard,Top,Side,Leader,Follower,Video", "camera bar lists " + cam.labels.join(", "));
  const wide = await c.bars();
  check(Object.values(wide).every((v) => v === "true"), "desktop: all bars open by default " + JSON.stringify(wide));

  // Bar defaults: Crossbody Lead (video) off; a DSL step without video
  await c.set("#capture-model", "smplx-clothed-capture");
  await c.set("#capture-figure", "Crossbody Lead");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await c.studio(); if (s.capture.state === "ready") break; }
  await sleep(500);
  s = await c.studio();
  let bb = await c.json("(() => { const e = document.getElementById('bar-button'); return { on: e.getAttribute('aria-pressed'), text: e.textContent }; })()");
  check(bb.on === "false" && s.capture.from === 1 && s.capture.to === 32, "Crossbody Lead (video): Bar off by default, full clip " + s.capture.from + "-" + s.capture.to);
  await c.click("#bar-button"); s = await c.studio();
  bb = await c.json("(() => { const e = document.getElementById('bar-button'); return { on: e.getAttribute('aria-pressed'), text: e.textContent }; })()");
  check(bb.on === "true" && s.capture.from === 1 && s.capture.to === 8, "Bar click: on, bar 1 (" + s.capture.from + "-" + s.capture.to + ", " + bb.text + ")");
  await c.click("#bar-button"); s = await c.studio();
  check(s.capture.from === 9 && s.capture.to === 16, "Bar click again: bar 2 (" + s.capture.from + "-" + s.capture.to + ")");
  for (let i = 0; i < 3; i++) await c.click("#bar-button");
  s = await c.studio();
  check(s.capture.from === 1 && s.capture.to === 32 && (await c.ev("document.getElementById('bar-button').getAttribute('aria-pressed')")) === "false", "after the last bar the button goes off again: full clip " + s.capture.from + "-" + s.capture.to);

  // visibility buttons on the capture model
  const vis = async () => { const st = await c.studio(); return [st.capture.leaderVisible, st.capture.followerVisible]; };
  const visBtn = (label) => "[...document.querySelectorAll('.panel.topbar button.segment')].find(b => b.textContent.trim() === '" + label + "')";
  check(await c.ev("[...document.querySelectorAll('.panel.topbar button.segment')].map(b => b.textContent.trim()).filter(t => ['Both','Leader','Follower'].includes(t)).join()") === "Both,Leader,Follower", "existing Both / Leader / Follower buttons present");
  await c.ev(visBtn("Leader") + ".click()"); await sleep(300);
  let v = await vis();
  check(v[0] === true && v[1] === false, "Crossbody Lead capture: 'Leader' shows only the leader (" + v + ")");
  await c.ev(visBtn("Follower") + ".click()"); await sleep(300);
  v = await vis();
  check(v[0] === false && v[1] === true, "Crossbody Lead capture: 'Follower' shows only the follower (" + v + ")");
  await c.ev(visBtn("Both") + ".click()"); await sleep(300);
  v = await vis();
  check(v[0] === true && v[1] === true, "Crossbody Lead capture: 'Both' shows both (" + v + ")");
  // top view hides both
  await c.click("#camera-bar button.camera-radio:nth-of-type(2)");
  await sleep(500);
  v = await vis();
  const topOn = await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Top').classList.contains('on')");
  check(topOn && v[0] === false && v[1] === false, "Top view: captured models hidden, only footprints (" + v + ")");
  const prints = await c.json("(window.salsaStudioFootprints ? window.salsaStudioFootprints() : (window.salsaStudioFootMarkers ? window.salsaStudioFootMarkers.prints?.() : null)) || []").catch(() => []);
  await c.shot("ui-top-view-crossbody.png");
  await c.click("#camera-bar button.camera-radio:nth-of-type(1)"); await sleep(400);
  v = await vis();
  check(v[0] === true && v[1] === true, "back to Standard: models shown again (" + v + ")");

  // Video view
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Video').click()"); await sleep(600);
  const vw = await c.json("window.salsaStudioCapture.view()");
  const wall = (await c.studio()).capture.videoWall;
  console.log("     video view camera " + JSON.stringify(vw.camera) + " target " + JSON.stringify(vw.target) + " wall " + JSON.stringify(wall && { visible: wall.visible }));
  await c.shot("ui-video-view.png");
  // hair + footprints screenshot on BasicStep clothed
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Standard').click()");
  await c.set("#capture-figure", "BasicStep"); await c.set("#capture-model", "smplx-clothed"); await sleep(1500);
  await c.ev("window.salsaStudioSmplx.seek(2.5)"); await sleep(500);
  const dslVis = async () => { const r = await c.json("window.salsaStudioSmplx.stages.clothed ? window.salsaStudioSmplx.rig() : window.salsaStudioSmplx.rig()"); return [r.Leader?.visible, r.Follower?.visible]; };
  await c.ev(visBtn("Leader") + ".click()"); await sleep(400);
  let dv = await dslVis();
  check(dv[0] === true && dv[1] === false, "SMPL-X Neutral (Clothed) BasicStep: 'Leader' shows only the leader (" + dv + ")");
  await c.ev(visBtn("Follower") + ".click()"); await sleep(400);
  dv = await dslVis();
  check(dv[0] === false && dv[1] === true, "SMPL-X Neutral (Clothed) BasicStep: 'Follower' shows only the follower (" + dv + ")");
  await c.ev(visBtn("Both") + ".click()"); await sleep(400);
  await c.shot("ui-basic-hair-footprints.png");
  await c.ev("window.salsaStudioSmplx.seek(0.5)"); await sleep(400);
  await c.shot("ui-basic-hair-footprints-count1.png");
  await c.set("#capture-figure", "Crossbody Lead"); await sleep(1500);
  await c.ev("window.salsaStudioCapture.seek(3.2)"); await sleep(500);
  await c.shot("ui-crossbody-footprints.png");
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Top').click()"); await sleep(600);
  await c.shot("ui-crossbody-top-view.png");
  // loop seam: pose near the end of the full clip vs the start
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Standard').click()");
  await c.shot("ui-desktop.png");
  c.chrome.proc?.kill?.();
}

// ---------- iPhone viewport (390 x 844) ----------
{
  const c = await open(9422, 390, 844, true);
  const s = await c.studio();
  check(s && s.frames > 5, "iPhone: viewer renders");
  const b = await c.bars();
  check(["Menu", "Sound", "Video", "Steps", "Camera"].every((k) => b[k] === "false"), "iPhone: Menu, Sound, Video, Steps and Camera collapsed by default " + JSON.stringify(b));
  check(await c.visible('[data-bar="Menu"]'), "iPhone: the Menu bar stays at the top");
  check(!(await c.visible(".panel.topbar select")), "iPhone: menu contents hidden while collapsed");
  await c.shot("iphone-default.png");
  await c.click('[data-bar="Menu"]');
  let b2 = await c.bars();
  check(b2.Menu === "true" && (await c.visible(".panel.topbar .title")), "iPhone: a click on Menu opens it");
  await c.shot("iphone-menu-open.png");
  await c.click(".panel.topbar .title");
  b2 = await c.bars();
  check(b2.Menu === "false", "iPhone: a click on 'Salsa Studio' closes the menu");
  await c.click('[data-bar="Sound"]');
  b2 = await c.bars();
  check(b2.Sound === "true" && (await c.visible(".instrument-strip .instrument-list")), "iPhone: Sound opens with band, Music, Metronome and Count");
  const soundParts = await c.json("[...document.querySelectorAll('.instrument-strip .strip-title, .instrument-strip [data-mute], .instrument-strip [data-voice]')].map(e => e.textContent.trim())");
  check(["Music", "Metronome", "Count"].every((t) => soundParts.includes(t)), "Sound bar contains " + soundParts.join(", "));
  await c.shot("iphone-sound-open.png");
  await c.click('[data-bar="Video"]');
  b2 = await c.bars();
  check(b2.Video === "true" && b2.Sound === "false" && (await c.visible("#capture-model")), "iPhone: opening Video closes Sound (one bar open at a time) " + JSON.stringify(b2));
  await c.shot("iphone-video-open.png");
  await c.click('[data-bar="Steps"]');
  b2 = await c.bars();
  check(b2.Steps === "true" && b2.Video === "false" && (await c.visible("#bar-button")) && (await c.visible(".transport .beats")), "iPhone: Steps opens with the Bar button and counts 1-8, Video closed " + JSON.stringify(b2));
  const bb = await c.json("(() => { const a = document.getElementById('bar-button').getBoundingClientRect(); const g = document.querySelector('.transport .beats').getBoundingClientRect(); return a.right <= g.left + 1 && Math.abs(a.top - g.top) < 20; })()");
  const order2 = await c.json("[...document.querySelector(String.fromCharCode(46) + 'transport').children].map(e => e.id || e.className)");
  check(bb || order2.indexOf("bar-button") < order2.findIndex(x => /beats/.test(x)), "iPhone: Bar button before the counts 1-8 (wrapped to the next row on a narrow screen): " + order2.join(", "));
  await c.shot("iphone-steps-open.png");
  await c.click('[data-bar="Camera"]');
  b2 = await c.bars();
  const labels = await c.json("[...document.querySelectorAll('#camera-bar button.camera-radio')].map(x => x.textContent.trim())");
  check(b2.Camera === "true" && b2.Steps === "false" && labels.length === 6, "iPhone: Camera opens on the right with " + labels.join(", ") + ", Steps closed");
  await c.shot("iphone-camera-open.png");
  const overflow = await c.ev("document.documentElement.scrollWidth <= innerWidth");
  check(overflow, "iPhone: no horizontal overflow");
}

if (failures.length) { console.log(failures.length + " check(s) failed"); process.exit(1); }
console.log("all UI checks passed");
process.exit(0);
