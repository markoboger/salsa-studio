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

// collapsed Menu, Video and Steps shrink to their toggle button only
async function compact(c, tag) {
  for (const [bar, sel] of [["Menu", ".panel.topbar"], ["Video", "#capture-bar"], ["Steps", ".transport"], ["Camera", "#camera-bar"], ["Sound", ".instrument-strip"]]) {
    const btn = '[data-bar="' + bar + '"]';
    const was = await c.ev("document.querySelector('" + btn + "').getAttribute('aria-expanded')");
    if (was === "true") { await c.click(btn); await sleep(250); }
    const w = await c.json("(() => { const e = document.querySelector('" + sel + "'); const t = e.querySelector('.bar-toggle'); return [e.getBoundingClientRect().width, t.getBoundingClientRect().width, getComputedStyle(e).backgroundColor]; })()");
    check(w[0] <= w[1] + (bar === "Camera" ? 14 : 2), tag + ": collapsed " + bar + " is only its toggle button (bar " + w[0].toFixed(0) + " px, button " + w[1].toFixed(0) + " px, background " + w[2] + ")");
    if (was === "true" && tag === "Desktop") { await c.click(btn); await sleep(250); }
  }
  await c.shot(tag.toLowerCase() + "-collapsed.png");
}

// the step counter in the top right is the single play/pause toggle (replaces the two Play buttons and the Stop button)
async function playToggle(c, tag) {
  const state = () => c.json(`(() => {
    const b = document.querySelector('button.count');
    if (!b) return null;
    const before = getComputedStyle(b, '::before'), after = getComputedStyle(b, '::after');
    const icon = b.querySelector('.count-icon'), num = b.querySelector('.count-number');
    const bi = getComputedStyle(icon, '::before'), ai = getComputedStyle(icon, '::after');
    const r = b.getBoundingClientRect(), n = num.getBoundingClientRect(), i = icon.getBoundingClientRect();
    const old = [...document.querySelectorAll('button')].filter(x => x.classList.contains('play') || x.classList.contains('top-play') || /^(Play|Pause|Stop|▶|⏸)$/.test(x.textContent.trim()));
    return {
      tag: b.tagName, type: b.getAttribute('type'), playing: b.classList.contains('playing'), pressed: b.getAttribute('aria-pressed'),
      label: b.getAttribute('aria-label'), title: b.title, cursor: getComputedStyle(b).cursor,
      number: num.textContent, iconBeforeNumber: i.right <= n.left + 1,
      triW: parseFloat(bi.borderLeftWidth), triL: parseFloat(bi.borderTopWidth), triBg: bi.backgroundColor,
      barBefore: bi.backgroundColor, barBeforeW: parseFloat(bi.width), barAfter: ai.content, barAfterW: parseFloat(ai.width), barAfterH: parseFloat(ai.height),
      right: innerWidth - r.right, top: r.top, left: r.left, numRight: n.right, numLeft: n.left, width: r.width, height: r.height,
      inView: r.left >= 0 && r.right <= innerWidth && r.top >= 0,
      oldButtons: old.length, oldTexts: old.map(x => x.className + ':' + x.textContent.trim()),
      studioPlaying: !!(window.salsaStudio && window.salsaStudio.playing),
    };
  })()`);
  const transparent = (col) => col === 'rgba(0, 0, 0, 0)' || col === 'transparent';
  let st = await state();
  check(st !== null && st.tag === 'BUTTON' && st.type === 'button', tag + ': the step counter is a button');
  check(st.oldButtons === 0, tag + ': no Play / Pause / Stop buttons besides the step counter (' + st.oldTexts.join(', ') + ')');
  check(!st.playing && !st.studioPlaying && st.pressed === 'false' && st.label === 'Play' && st.title === 'Play', tag + ': paused: play triangle state, aria-pressed=false, label Play (' + JSON.stringify([st.playing, st.pressed, st.label]) + ')');
  check(st.triW > st.triL && st.iconBeforeNumber && st.cursor === 'pointer', tag + ': paused: a right-pointing triangle before the number ' + st.number + ', pointer cursor (triangle ' + st.triW + 'x' + (2 * st.triL) + ')');
  check(st.inView, tag + ': the step-counter toggle is fully in view (top ' + st.top.toFixed(0) + ', right gap ' + st.right.toFixed(0) + ')');
  await c.shot(tag.toLowerCase() + '-counter-paused.png');
  const pausedBox = st;
  await c.click('button.count'); await sleep(700);
  st = await state();
  check(st.studioPlaying && st.playing && st.pressed === 'true' && st.label === 'Pause' && st.title === 'Pause', tag + ': click on the step counter starts playback: pause icon state, aria-pressed=true, label Pause');
  check(!transparent(st.barBefore) && st.barAfter !== 'none' && !transparent(st.barAfter) && Math.abs(st.barBeforeW - st.barAfterW) < 0.5 && st.barAfterH > st.barAfterW,
    tag + ': playing: two vertical pause bars (widths ' + st.barBeforeW.toFixed(1) + ' / ' + st.barAfterW.toFixed(1) + ', height ' + st.barAfterH.toFixed(1) + ')');
  check(Math.abs(st.numRight - pausedBox.numRight) < 0.5 && Math.abs(st.width - pausedBox.width) < 0.5, tag + ': no layout jump when switching to pause bars (number right ' + pausedBox.numRight.toFixed(1) + ' -> ' + st.numRight.toFixed(1) + ', width ' + pausedBox.width.toFixed(1) + ' -> ' + st.width.toFixed(1) + ')');
  await c.shot(tag.toLowerCase() + '-counter-playing.png');
  await sleep(500);
  await c.click('button.count'); await sleep(500);
  st = await state();
  check(!st.studioPlaying && !st.playing && st.pressed === 'false' && st.label === 'Play', tag + ': second click on the step counter pauses');
  check(st.triW > st.triL && (st.barAfter === 'none' || st.barAfter === 'normal'), tag + ': paused again: the play triangle is back (second bar ' + st.barAfter + ')');
  check(Math.abs(st.numRight - pausedBox.numRight) < 0.5, tag + ': no layout jump when switching back to the play triangle');
  // keyboard: the focused toggle reacts to Enter / Space like any button
  await c.ev("document.querySelector('button.count').focus()");
  await c.chrome.send('Input.dispatchKeyEvent', { type: 'keyDown', key: 'Enter', code: 'Enter', windowsVirtualKeyCode: 13, text: '\r' });
  await c.chrome.send('Input.dispatchKeyEvent', { type: 'keyUp', key: 'Enter', code: 'Enter', windowsVirtualKeyCode: 13 });
  await sleep(600); st = await state();
  check(st.studioPlaying && st.playing, tag + ': Enter on the focused step counter starts playback');
  await c.chrome.send('Input.dispatchKeyEvent', { type: 'keyDown', key: ' ', code: 'Space', windowsVirtualKeyCode: 32, text: ' ' });
  await c.chrome.send('Input.dispatchKeyEvent', { type: 'keyUp', key: ' ', code: 'Space', windowsVirtualKeyCode: 32 });
  await sleep(600); st = await state();
  check(!st.studioPlaying && !st.playing, tag + ': Space on the focused step counter pauses');
  await c.ev("document.querySelector('button.count').blur()");
}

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
  const ib = order.indexOf("bar-group"), ig = order.findIndex((x) => /beats/.test(x));
  check(ib >= 0 && ig === ib + 1, "Bar selection sits directly before the counts 1-8 in the bottom bar (" + order.join(", ") + ")");
  check(await c.ev("[...document.querySelectorAll('#capture-bar label .caption')].map(e => e.textContent).join()").then((t) => !t.split(",").includes("Bar")), "rest of the video / capture bar unchanged (no Bar caption)");
  // camera bar on the right
  const cam = await c.json("(() => { const b = document.getElementById('camera-bar'); const r = b.getBoundingClientRect(); return { right: innerWidth - r.right, left: r.left, labels: [...b.querySelectorAll('button.camera-radio')].map(x => x.textContent.trim()), inTop: !!document.querySelector('.panel.topbar .camera-radios') }; })()");
  check(!cam.inTop && cam.right < 40 && cam.left > 720, "camera bar on the right side, not in the top bar (right gap " + cam.right.toFixed(0) + " px)");
  check(cam.labels.join() === "Standard,Top,Side,Leader,Follower,Video,Leaderboard,Followerboard", "camera bar lists " + cam.labels.join(", "));
  const wide = await c.bars();
  check(Object.values(wide).every((v) => v === "true"), "desktop: all bars open by default " + JSON.stringify(wide));

  // Bar defaults: Crossbody Lead (video) off; a DSL step without video
  await c.set("#capture-model", "smplx-clothed-capture");
  await c.set("#capture-figure", "Crossbody Lead");
  for (let i = 0; i < 100; i++) { await sleep(200); s = await c.studio(); if (s.capture.state === "ready") break; }
  await sleep(500);
  s = await c.studio();
  const barState = () => c.json("(() => {" +
    "const g = document.getElementById('bar-group');" +
    "const hStart = g.querySelector('[data-bar-handle=\"start\"]');" +
    "const hEnd = g.querySelector('[data-bar-handle=\"end\"]');" +
    "const br = g.querySelector('.bar-bracket').getBoundingClientRect();" +
    "return {" +
      "range: g.getAttribute('data-range')," +
      "cur: g.getAttribute('data-current-bar')," +
      "bars: [...g.querySelectorAll('button.bar-chip')].map(b => b.textContent + (b.classList.contains('in-range') ? '*' : ' ') + (b.classList.contains('current') ? '@' : '')).join(' ')," +
      "label: g.querySelector('.bar-label').textContent," +
      "handlesVisible: getComputedStyle(hStart).display !== 'none' && getComputedStyle(hEnd).display !== 'none'," +
      "bracketWidth: Math.round(br.width)," +
      "ariaStart: hStart.getAttribute('aria-valuenow')," +
      "ariaEnd: hEnd.getAttribute('aria-valuenow')" +
    "};" +
  "})()");
  const tapBar = async (n) => { await c.ev("document.querySelector('[data-bar-select=\"" + n + "\"]').click()"); await sleep(250); return c.studio(); };
  const dragHandle = async (which, targetBar) => {
    await c.ev("(() => {" +
      "const h = document.querySelector('[data-bar-handle=\"" + which + "\"]');" +
      "const chip = document.querySelector('[data-bar-select=\"" + targetBar + "\"]');" +
      "const hr = h.getBoundingClientRect(); const cr = chip.getBoundingClientRect();" +
      "const cx = cr.left + cr.width / 2; const cy = hr.top + hr.height / 2;" +
      "h.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 1, clientX: hr.left + hr.width / 2, clientY: cy }));" +
      "window.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, cancelable: true, pointerId: 1, clientX: cx, clientY: cy }));" +
      "window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 1, clientX: cx, clientY: cy }));" +
    "})()");
    await sleep(250);
    return c.studio();
  };
  let bs = await barState();
  check(bs.label === "Bar" && bs.range === "1-4" && bs.cur === "1" && bs.handlesVisible && bs.bracketWidth > 80 && s.capture.from === 1 && s.capture.to === 32,
    "Variant B default: Bar 1..4 full clip selected with gold bracket & handles, current bar 1 (" + JSON.stringify(bs) + ")");
  // tap bar chip 2: jumps playhead ring to bar 2 without changing full range
  s = await tapBar(2); bs = await barState();
  check(bs.range === "1-4" && bs.cur === "2" && s.capture.clipBar === 2, "Variant B tap chip 2: jumps to bar 2 (" + JSON.stringify(bs) + ", clipBar=" + s.capture.clipBar + ")");
  // drag right handle to bar 3 -> range 1-3 (1..24), playhead stays on bar 2
  s = await dragHandle("end", 3); bs = await barState();
  check(bs.range === "1-3" && bs.cur === "2" && s.capture.from === 1 && s.capture.to === 24 && bs.ariaEnd === "3",
    "Variant B drag right handle to 3: range 1-3, counts 1-24, current bar 2 (" + JSON.stringify(bs) + ")");
  // capture a screenshot right in the mockup state (range 1-3, current bar 2)!
  await c.shot("ui-variant-b-range-1-3-bar-2.png");
  // drag left handle to bar 2 -> range 2-3 (9..24), playhead stays on bar 2
  s = await dragHandle("start", 2); bs = await barState();
  check(bs.range === "2-3" && bs.cur === "2" && s.capture.from === 9 && s.capture.to === 24 && bs.ariaStart === "2",
    "Variant B drag left handle to 2: range 2-3, counts 9-24 (" + JSON.stringify(bs) + ")");
  // tap chip 4 (outside 2-3): expands range to 2-4 and jumps playhead to bar 4
  s = await tapBar(4); bs = await barState();
  check(bs.range === "2-4" && bs.cur === "4" && s.capture.from === 9 && s.capture.to === 32 && s.capture.clipBar === 4,
    "Variant B tap chip 4 outside 2-3: expands to 2-4 and jumps to bar 4 (" + JSON.stringify(bs) + ")");
  // steps 1..8 work inside the selected bar range: count button 3 pauses on count 3 of the current bar
  await c.click(".transport button.beat[data-count=\"3\"]"); await sleep(300); s = await c.studio(); bs = await barState();
  check(s.capture.count === 3 && bs.cur === "4", "steps 1..8 usable within bar range 2..4: count button 3 -> count " + s.capture.count + " (clip bar " + s.capture.clipBar + ")");
  // keyboard adjustment on start handle: ArrowLeft widens 2-4 -> 1-4
  await c.ev("(() => { const h = document.querySelector('[data-bar-handle=\"start\"]'); h.focus(); h.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowLeft', bubbles: true, cancelable: true })); })()");
  await sleep(250); s = await c.studio(); bs = await barState();
  check(bs.range === "1-4" && s.capture.from === 1 && s.capture.to === 32, "Variant B keyboard ArrowLeft on start handle widens to 1-4 (" + bs.range + ")");
  // narrow with handles then double-click strip to reset full clip
  s = await dragHandle("start", 3); bs = await barState();
  check(bs.range === "3-4" && s.capture.from === 17 && s.capture.to === 32, "Variant B drag start handle to 3: 3-4 (" + bs.range + ")");
  await c.ev("document.querySelector('#bar-group .bar-strip').dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))");
  await sleep(250); s = await c.studio(); bs = await barState();
  check(bs.range === "1-4" && s.capture.from === 1 && s.capture.to === 32, "Variant B dblclick resets full clip 1-4 (" + bs.range + ")");
  // video BPM and speed buttons in the Steps bar, gone from the Video bar
  const inVideo = await c.ev("document.getElementById('capture-bar').contains(document.getElementById('capture-bpm-video'))");
  const inSteps = await c.ev("document.querySelector('.transport').contains(document.getElementById('capture-bpm-video')) && document.querySelector('.transport').contains(document.getElementById('steps-speed'))");
  const bpmText = await c.ev("document.getElementById('capture-bpm-video').textContent");
  check(!inVideo && inSteps && /^[0-9]+ BPM$/.test(bpmText), "video BPM button (" + bpmText + ") is in the Steps bar, not in the Video bar");
  await c.ev("document.getElementById('capture-bpm-entry').click()"); await sleep(300);
  await c.ev("document.getElementById('capture-bpm-video').click()"); await sleep(300); s = await c.studio();
  const bpmActive = await c.ev("document.getElementById('capture-bpm-video').classList.contains('active')");
  check(Math.abs(s.capture.bpm - s.capture.sourceBpm) < 0.5 && bpmActive, "video BPM button sets the video tempo " + s.capture.bpm + " and is marked active");
  const speeds = [];
  for (let i = 0; i < 3; i++) { await c.ev("document.getElementById('steps-speed').click()"); await sleep(300); s = await c.studio(); speeds.push((await c.ev("document.getElementById('steps-speed').textContent")) + "=" + (s.capture.bpm / s.capture.sourceBpm).toFixed(2)); }
  check(speeds.join() === "0.75x=0.75,0.5x=0.50,1x=1.00", "speed button cycles 0.75x, 0.5x, 1x (0.25x would be below the 80 BPM minimum): " + speeds.join(", "));
  await c.shot("ui-bars-bpm.png");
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
  // Leaderboard whiteboard view (read-only on camera click; click 3D board to edit centered; other cameras dock side-right)
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Leaderboard').click()"); await sleep(600);
  const lbRead = await c.json("window.salsaStudioLeaderboard()");
  check(lbRead && lbRead.visible && lbRead.editorOpen === false, "Leaderboard camera preset opens in read-only mode (editor closed)");
  // Click center of the 3D whiteboard canvas while in Leaderboard camera -> opens centered editor
  await c.ev("(() => { const cv = document.querySelector('#app canvas'); const r = cv.getBoundingClientRect(); const cx = r.left + r.width / 2, cy = r.top + r.height / 2; cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, clientX: cx, clientY: cy })); cv.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, clientX: cx, clientY: cy })); })()"); await sleep(350);
  const lb1 = await c.json("window.salsaStudioLeaderboard()");
  const lbDom = await c.json("(() => { const ed = document.getElementById('leaderboard-editor'); const cat = ed.querySelector('input.lb-category'); const camBar = document.getElementById('camera-bar').getBoundingClientRect(); const soundBar = document.querySelector('.instrument-strip').getBoundingClientRect(); return { open: ed.classList.contains('open'), centered: ed.classList.contains('centered'), tag: cat && cat.tagName, type: cat && cat.type, list: cat && cat.getAttribute('list'), dlCount: document.querySelectorAll('#leaderboard-categories option').length, camBottom: Math.round(camBar.bottom), soundTop: Math.round(soundBar.top) }; })()");
  check(lb1 && lb1.visible && lb1.editorOpen && lb1.placement === "centered" && lbDom.centered, "Clicking 3D whiteboard in Leaderboard camera opens centered editor (" + JSON.stringify({ editorOpen: lb1.editorOpen, placement: lb1.placement }) + ")");
  check(lbDom.open && lbDom.tag === "INPUT" && lbDom.type === "text" && lbDom.list === "leaderboard-categories" && lbDom.dlCount >= 6, "Leaderboard category is a free-text input with datalist suggestions (" + JSON.stringify(lbDom) + ")");
  check(lbDom.camBottom <= lbDom.soundTop + 2, "Camera bar does not overlap Sound bar (camera bottom " + lbDom.camBottom + " px, sound top " + lbDom.soundTop + " px)");
  const lbW = await c.json("(() => { const s = window.salsaStudioLeaderboard(); const ed = document.getElementById('leaderboard-editor'); return { yaw: s.layout.yaw, cx: s.layout.center[0], cz: s.layout.center[2], dir: !!ed.querySelector('select.lb-direction'), turn: !!ed.querySelector('input.lb-turn'), th: [...ed.querySelectorAll('thead th')].map(t => t.textContent).join(','), bar: (ed.querySelector('.lb-bar-label') || {}).textContent, prev: !!ed.querySelector('button.lb-prev-bar'), next: !!ed.querySelector('button.lb-next-bar'), cats: s.categories }; })()");
  check(Math.abs(lbW.yaw - Math.PI / 4) < 1e-6 && lbW.cx < -3 && lbW.cz > -3.2 && lbW.cz < 0, "Leaderboard is the +45 deg left wing flush with Video Wall (" + JSON.stringify({ yaw: lbW.yaw, x: lbW.cx, z: lbW.cz }) + ")");
  check(lbW.dir && lbW.turn && lbW.th === "Bar,Count,Category,Foot,Direction,Turn,Pivot,Rule,Exc,Status,Note" && lbW.cats.includes("Turn") && lbW.prev && lbW.next, "Leaderboard has exact column order incl. Direction, Turn & Pivot (" + lbW.th + ")");
  // Type custom category + direction + turn + exception and verify 3D canvas redraws
  const drawsBefore = lb1.canvasDraws;
  await c.ev("(() => { const inp = document.querySelector('#leaderboard-editor tbody tr:nth-child(3) input.lb-category'); inp.value = 'Heel Twist'; inp.dispatchEvent(new Event('input', { bubbles: true })); const dir = document.querySelector('#leaderboard-editor tbody tr:nth-child(3) select.lb-direction'); dir.value = 'L'; dir.dispatchEvent(new Event('change', { bubbles: true })); const t = document.querySelector('#leaderboard-editor tbody tr:nth-child(6) input.lb-turn'); t.value = '-90'; t.dispatchEvent(new Event('input', { bubbles: true })); const pv = document.querySelector('#leaderboard-editor tbody tr:nth-child(6) input.lb-pivot'); pv.value = '45'; pv.dispatchEvent(new Event('input', { bubbles: true })); const exc = document.querySelector('#leaderboard-editor tbody tr:nth-child(2) input.lb-exception'); exc.checked = true; exc.dispatchEvent(new Event('change', { bubbles: true })); })()"); await sleep(350);
  const lb2 = await c.json("window.salsaStudioLeaderboard()");
  check(lb2.hasEdits && lb2.rows[1].category === "Heel Twist" && lb2.rows[1].direction === "Left" && lb2.rows[4].turn === -90 && lb2.rows[4].pivot === 45 && lb2.categories.includes("Heel Twist") && lb2.rows[0].exception === true && lb2.rows[0].status === "Exception" && lb2.canvasDraws > drawsBefore, "Leaderboard edits update Category, Direction, Turn, Pivot, Exception and 3D canvas");
  await c.shot("ui-leaderboard-view.png");
  // Space inside input does NOT toggle playback; outside input DOES toggle playback
  const playing0 = (await c.studio()).playing;
  await c.ev("(() => { const t = document.querySelector('#leaderboard-editor input.lb-note'); t.focus(); t.dispatchEvent(new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true, cancelable: true })); })()"); await sleep(250);
  check((await c.studio()).playing === playing0, "Space inside a Leaderboard field does not toggle playback");
  const prevented = await c.ev("(() => { document.activeElement && document.activeElement.blur(); const e = new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true, cancelable: true }); document.body.dispatchEvent(e); return e.defaultPrevented; })()"); await sleep(400);
  const playing1 = (await c.studio()).playing;
  check(playing1 !== playing0 && prevented === true, "Space toggles play/pause with preventDefault (" + playing0 + " -> " + playing1 + ")");
  await c.ev("document.body.dispatchEvent(new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true, cancelable: true }))"); await sleep(400);
  check((await c.studio()).playing === playing0, "Space again toggles back");
  // Reset restores defaults
  await c.click("#leaderboard-editor button.lb-reset"); await sleep(300);
  const lb3 = await c.json("window.salsaStudioLeaderboard()");
  check(!lb3.hasEdits && lb3.rows[0].exception === false, "Leaderboard Reset restores figure defaults");
  // Switching to Standard camera while editor is open docks it side-right (no overlap with Camera bar)
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Standard').click()"); await sleep(400);
  const lbSide = await c.json("(() => { const s = window.salsaStudioLeaderboard(); const er = document.getElementById('leaderboard-editor').getBoundingClientRect(); const cr = document.getElementById('camera-bar').getBoundingClientRect(); return { open: s.editorOpen, placement: s.placement, edRight: Math.round(er.right), camLeft: Math.round(cr.left) }; })()");
  check(lbSide.open && lbSide.placement === "side-right" && lbSide.edRight <= lbSide.camLeft + 2, "Other camera docks open Leaderboard editor side-right without overlapping Camera bar (" + JSON.stringify(lbSide) + ")");
  await countThenArrows(c, "leaderboard", 1, 5, "Leaderboard (desktop figure)");
  await countThenArrows(c, "followerboard", 1, 3, "Followerboard (desktop figure)");
  await c.click("#leaderboard-editor button.lb-close"); await sleep(200);
  // Followerboard (-45 deg right wing): read-only on camera click, click 3D board -> centered, switch camera -> side-right
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Followerboard').click()"); await sleep(600);
  const fbRead = await c.json("window.salsaStudioFollowerboard()");
  check(fbRead && fbRead.visible && fbRead.dancer === "Follower" && fbRead.editorOpen === false, "Followerboard camera preset opens in read-only mode (editor closed)");
  check(Math.abs(fbRead.layout.yaw + Math.PI / 4) < 1e-6 && Math.abs(fbRead.layout.center[0] + lbW.cx) < 1e-4 && Math.abs(fbRead.layout.center[2] - lbW.cz) < 1e-4, "Followerboard is exact -45 deg mirror of Leaderboard (" + JSON.stringify(fbRead.layout) + ")");
  await c.ev("(() => { const cv = document.querySelector('#app canvas'); const r = cv.getBoundingClientRect(); const cx = r.left + r.width / 2, cy = r.top + r.height / 2; cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, clientX: cx, clientY: cy })); cv.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, clientX: cx, clientY: cy })); })()"); await sleep(350);
  const fb1 = await c.json("window.salsaStudioFollowerboard()");
  const fbDom = await c.json("(() => { const ed = document.getElementById('followerboard-editor'); return { open: ed.classList.contains('open'), centered: ed.classList.contains('centered'), th: [...ed.querySelectorAll('thead th')].map(t => t.textContent).join(',') }; })()");
  check(fb1.editorOpen && fb1.placement === "centered" && fbDom.open && fbDom.centered && fbDom.th === "Bar,Count,Category,Foot,Direction,Turn,Pivot,Rule,Exc,Status,Note", "Clicking 3D Followerboard opens centered Follower editor with exact columns (" + JSON.stringify(fbDom) + ")");
  await c.shot("ui-followerboard-view.png");
  await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Standard').click()"); await sleep(400);
  const fbSide = await c.json("(() => { const s = window.salsaStudioFollowerboard(); const er = document.getElementById('followerboard-editor').getBoundingClientRect(); const cr = document.getElementById('camera-bar').getBoundingClientRect(); return { open: s.editorOpen, placement: s.placement, edRight: Math.round(er.right), camLeft: Math.round(cr.left) }; })()");
  check(fbSide.open && fbSide.placement === "side-right" && fbSide.edRight <= fbSide.camLeft + 2, "Other camera docks open Followerboard editor side-right without overlapping Camera bar (" + JSON.stringify(fbSide) + ")");
  await c.click("#followerboard-editor button.lb-close"); await sleep(200);
  await c.click("#leaderboard-editor button.lb-close"); await sleep(200);
  check(!(await c.json("window.salsaStudioLeaderboard()")).editorOpen, "Leaderboard close button closes editor");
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
  await playToggle(c, "Desktop");
  await compact(c, "Desktop");
  c.chrome.proc?.kill?.();
}


// click a count button on a board, then step with arrow keys on the page (focus must not stay in the board)
async function countThenArrows(c, board, bar, count, tag) {
  const api = board === "leaderboard" ? "salsaStudioLeaderboard" : "salsaStudioFollowerboard";
  const act = async () => { await sleep(450); const s = await c.json("window." + api + "()"); return [s.activeBar, s.activeCount]; };
  const key = (k) => c.ev("(() => { const t = document.activeElement && document.activeElement !== document.body ? document.activeElement : document.body; t.dispatchEvent(new KeyboardEvent('keydown', { key: '" + k + "', code: '" + k + "', bubbles: true, cancelable: true })); })()");
  await c.ev("document.querySelector('#" + board + "-editor tr[data-lb-bar=\"" + bar + "\"][data-count=\"" + count + "\"] button.lb-count-btn').click()");
  const a0 = await act();
  const focusOnBtn = await c.ev("!!(document.activeElement && document.activeElement.classList && document.activeElement.classList.contains('lb-count-btn'))");
  check(a0[0] === bar && a0[1] === count && !focusOnBtn, tag + ": count click jumps to bar " + bar + " count " + count + " (" + a0 + "), focus released");
  await key("ArrowRight"); const a1 = await act();
  const nb = count === 8 ? bar + 1 : bar, nc = count === 8 ? 1 : count + 1;
  check(a1[0] === nb && a1[1] === nc, tag + ": ArrowRight steps on from the clicked count to " + nb + "/" + nc + " (" + a1 + ")");
  await key("ArrowLeft"); await key("ArrowLeft"); const a2 = await act();
  const pb = count === 1 ? bar - 1 : bar, pc = count === 1 ? 8 : count - 1;
  check(a2[0] === pb && a2[1] === pc, tag + ": ArrowLeft x2 steps back from there to " + pb + "/" + pc + " (" + a2 + ")");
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
  check(b2.Steps === "true" && b2.Video === "false" && (await c.visible("#bar-group")) && (await c.visible(".transport .beats")), "iPhone: Steps opens with the Bar button and counts 1-8, Video closed " + JSON.stringify(b2));
  const bb = await c.json("(() => { const a = document.getElementById('bar-group').getBoundingClientRect(); const g = document.querySelector('.transport .beats').getBoundingClientRect(); return a.right <= g.left + 1 && Math.abs(a.top - g.top) < 20; })()");
  const order2 = await c.json("[...document.querySelector(String.fromCharCode(46) + 'transport').children].map(e => e.id || e.className)");
  check(bb || order2.indexOf("bar-group") < order2.findIndex(x => /beats/.test(x)), "iPhone: Bar button before the counts 1-8 (wrapped to the next row on a narrow screen): " + order2.join(", "));
  await c.shot("iphone-steps-open.png");
  const iphoneBar = await c.json("(() => { const g = document.getElementById('bar-group'); const s = g.querySelector('.bar-strip'); const r = s.getBoundingClientRect(); return { chips: g.querySelectorAll('button.bar-chip').length, range: g.getAttribute('data-range'), cur: g.getAttribute('data-current-bar'), right: Math.round(r.right), iw: innerWidth }; })()");
  check(iphoneBar.chips >= 1 && iphoneBar.right <= iphoneBar.iw, "iPhone: Variant B bar strip fits cleanly (" + JSON.stringify(iphoneBar) + ")");
  await c.click('[data-bar="Camera"]');
  b2 = await c.bars();
  const labels = await c.json("[...document.querySelectorAll('#camera-bar button.camera-radio')].map(x => x.textContent.trim())");
  check(b2.Camera === "true" && b2.Steps === "false" && labels.length === 8, "iPhone: Camera opens on the right with " + labels.join(", ") + ", Steps closed");
  await c.shot("iphone-camera-open.png");
  const overflow = await c.ev("document.documentElement.scrollWidth <= innerWidth");
  check(overflow, "iPhone: no horizontal overflow");
  await playToggle(c, "iPhone");
  await compact(c, "iPhone");
}

// Camera presets after a reload on the captured Crossbody Lead model (bug of 18 Dec 2026: only Video switched).
{
  const c = await open(9423, 1440, 900, false);
  await c.set("#capture-model", "smplx-clothed-capture");
  await c.set("#capture-figure", "Crossbody Lead");
  let s;
  for (let i = 0; i < 100; i++) { await sleep(200); s = await c.studio(); if (s.capture.state === "ready") break; }
  await c.chrome.send("Page.reload", {});
  await sleep(4000);
  for (let i = 0; i < 100; i++) { await sleep(200); s = await c.studio(); if (s.capture && s.capture.state === "ready") break; }
  await sleep(800);
  s = await c.studio();
  check(s.capture && s.capture.state === "ready", "after reload: captured Crossbody Lead model restored (" + (s.capture && s.capture.model) + ")");
  const view = () => c.json("(() => { const v = window.salsaStudioCapture.view(); const s = window.salsaStudio; return { cam: v.camera.map(x => +x.toFixed(3)), tgt: v.target.map(x => +x.toFixed(3)), preset: s.cameraPreset, vis: [s.capture.leaderVisible, s.capture.followerVisible], prints: s.footprintsShown }; })()");
  const press = async (name) => { await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === '" + name + "').click()"); await sleep(600); return view(); };
  const dist = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]);
  let prev = await view();
  const seen = {};
  for (const name of ["Top", "Standard", "Side", "Standard", "Leader", "Follower", "Standard", "Video", "Leaderboard", "Followerboard", "Standard", "Top", "Video", "Standard"]) {
    const v = await press(name);
    const moved = dist(v.cam, prev.cam) > 0.05 || dist(v.tgt, prev.tgt) > 0.05;
    const modelsOk = name === "Top" || name === "Video" || name === "Leaderboard" || name === "Followerboard" ? v.vis[0] === false && v.vis[1] === false : v.vis[0] === true && v.vis[1] === true;
    check(moved && modelsOk && (name === 'Standard' ? ['Standard','Front'].includes(v.preset) : (name === 'Leader' || name === 'Follower' ? v.preset === 'Behind' + name : v.preset === name)), "after reload, camera '" + name + "': camera/target moved " + JSON.stringify(prev.cam) + " -> " + JSON.stringify(v.cam) + ", preset " + v.preset + ", models " + JSON.stringify(v.vis));
    seen[name] = v.cam;
    prev = v;
    if (name === "Leader") await c.shot("cam-leader.png");
    if (name === "Follower") await c.shot("cam-follower.png");
  }
  await press("Leaderboard");
  // Click 3D board to open centered editor on Crossbody Lead
  await c.ev("(() => { const cv = document.querySelector('#app canvas'); const r = cv.getBoundingClientRect(); const cx = r.left + r.width / 2, cy = r.top + r.height / 2; cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, clientX: cx, clientY: cy })); cv.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, clientX: cx, clientY: cy })); })()"); await sleep(350);
  const cb0 = await c.json("window.salsaStudioLeaderboard()");
  check(cb0.viewport.scrollable && cb0.viewport.startBar === 1 && cb0.viewport.endBar === 2 && cb0.viewport.totalBars === 4, "Crossbody Lead Leaderboard: 2-bar scrollable viewport (" + JSON.stringify(cb0.viewport) + ")");
  await c.click("#leaderboard-editor button.lb-next-bar"); await sleep(350);
  const cb1 = await c.json("window.salsaStudioLeaderboard()");
  const barsSeen = [...new Set(cb1.rows.map(r => r.bar))];
  check(cb1.barCount === 4 && barsSeen.join(",") === "1,2,3,4" && cb1.viewport.startBar === 2 && cb1.viewport.endBar === 3, "Crossbody Lead Leaderboard: bars 1..4, Next Bar shifts 2-bar viewport 1-2 -> 2-3 (" + JSON.stringify(cb1.viewport) + ")");
  await c.click("#leaderboard-editor button.lb-prev-bar"); await sleep(350);
  const cb2 = await c.json("window.salsaStudioLeaderboard()");
  check(cb2.viewport.startBar === 1 && cb2.viewport.endBar === 2, "Crossbody Lead Leaderboard: Prev Bar shifts viewport back to 1-2 (" + JSON.stringify(cb2.viewport) + ")");
  await c.shot("ui-leaderboard-crossbody.png");
  // bar dividers with the bar's Move (Crossbody Lead: Basic Step / Crossbody Lead alternating), edit, Reset
  const divs = await c.json("[...document.querySelectorAll('#leaderboard-editor tr.lb-bar-divider input.lb-move')].map(i => i.value)");
  check(divs.join("|") === "Basic Step|Crossbody Lead|Basic Step|Crossbody Lead", "Leaderboard: bar divider rows with default Moves (" + divs.join(", ") + ")");
  const fdivs = await c.json("[...document.querySelectorAll('#followerboard-editor tr.lb-bar-divider input.lb-move')].map(i => i.value)");
  check(fdivs.length === 4, "Followerboard: bar divider rows (" + fdivs.join(", ") + ")");
  await c.ev("(() => { const i = document.querySelector('#leaderboard-editor tr.lb-bar-divider[data-lb-divider=\"3\"] input.lb-move'); i.value = 'Right Turn'; i.dispatchEvent(new Event('input', { bubbles: true })); i.blur(); })()"); await sleep(400);
  const mv = await c.json("(() => { const s = window.salsaStudioLeaderboard(); return { m: s.barMoves, edits: s.hasEdits, stored: (localStorage.getItem('salsa-studio.leaderboard.edits.v1') || '').includes('m=Right Turn') }; })()");
  check(mv.m["3"] === "Right Turn" && mv.edits && mv.stored, "Leaderboard: Move of bar 3 edited and stored (" + JSON.stringify(mv) + ")");
  await c.ev("document.querySelector('#leaderboard-editor button.lb-reset').click()"); await sleep(400);
  const mv2 = await c.json("window.salsaStudioLeaderboard().barMoves");
  check(mv2["3"] === "Basic Step", "Leaderboard: Reset restores the default Move of bar 3 (" + mv2["3"] + ")");
  const autoCb = await c.json("(() => { const lr = window.salsaStudioLeaderboard().rows; const fr = window.salsaStudioFollowerboard().rows; return { dirs: lr.filter(x => x.direction !== '\u2014').length, turns: lr.filter(x => typeof x.turn === 'number' && x.turn !== 0).length, lPivots: lr.filter(x => typeof x.pivot === 'number' && x.pivot !== 0).length, fPivots: fr.filter(x => typeof x.pivot === 'number' && x.pivot !== 0).length, lBars: [...new Set(lr.filter(x => x.foot !== '\u2014').map(x => x.bar))].length, fBars: [...new Set(fr.filter(x => x.foot !== '\u2014').map(x => x.bar))].length }; })()");
  check(autoCb.dirs > 0 && autoCb.turns > 0 && autoCb.lPivots > 0 && autoCb.fPivots > 0 && autoCb.lBars === 4 && autoCb.fBars === 4, "Crossbody Lead: immediate 4-bar automatic Direction, Turn & Pivot analysis on both boards (" + JSON.stringify(autoCb) + ")");
  // Check 3D PivotArc on floor in Standard camera at Bar 2 Count 6 (beat 13):
  // stationary arc, monotonic progress indicator, ball-of-foot footprint rotation, and no arrow on non-pivot counts
  await press("Standard");
  const pivotSnaps = [];
  for (const frac of [0.0, 0.25, 0.5, 0.75]) {
    await c.ev("window.salsaStudioCapture.seek(" + (13 + frac) + ")"); await sleep(250);
    const arcs = await c.json("window.salsaStudioFootMarkers.pivotArcs()");
    const fps  = await c.json("window.salsaFootprints ? window.salsaFootprints.items : []");
    pivotSnaps.push({ frac, arcs, fps });
  }
  const pArcs = pivotSnaps[0].arcs;
  const lArc0 = pArcs.find(a => a.dancer === "Leader" && a.pivotDeg !== 0);
  check(pArcs.length >= 1 && !!lArc0, "Crossbody Lead Bar 2 Count 6: 3D circular-arc Pivot arrow rendered on floor (" + JSON.stringify(pArcs) + ")");
  if (lArc0) {
    const lArcs = pivotSnaps.map(s => s.arcs.find(a => a.dancer === "Leader" && a.foot === lArc0.foot));
    const stationary = lArcs.every(a => a &&
      Math.abs(a.wx - lArc0.wx) < 1e-6 &&
      Math.abs(a.wz - lArc0.wz) < 1e-6 &&
      Math.abs(a.startYaw - lArc0.startYaw) < 1e-6 &&
      Math.abs(a.endYaw - lArc0.endYaw) < 1e-6 &&
      Math.abs(a.radius - lArc0.radius) < 1e-6);
    check(stationary, "PivotArc stays completely stationary across beat 13.0 -> 13.75 (" + JSON.stringify(lArcs.map(a => ({ wx: a?.wx, wz: a?.wz, s: a?.startYaw, p: a?.progress }))) + ")");
    const progs = lArcs.map(a => a?.progress ?? -1);
    const monoProg = progs.every((v, i) => i === 0 || v > progs[i - 1]) && Math.abs(progs[0]) < 0.02 && Math.abs(progs[3] - 0.75) < 0.05;
    check(monoProg, "PivotArc progress indicator advances monotonically (" + JSON.stringify(progs) + ")");
    // Verify supporting footprint rotates around its ball of foot (ballX/ballZ invariant, yaw tracks currentYaw)
    const fpSnaps = pivotSnaps.map(s => s.fps.find(fp => fp.dancer === "Leader" && fp.foot === lArc0.foot &&
      Math.hypot(fp.ballX - lArc0.wx, fp.ballZ - lArc0.wz) < 0.02));
    const ballStable = fpSnaps.every((fp, i) => fp &&
      Math.hypot(fp.ballX - fpSnaps[0].ballX, fp.ballZ - fpSnaps[0].ballZ) < 1e-5 &&
      Math.abs(fp.yaw - lArcs[i].currentYaw) < 1e-4);
    check(ballStable, "Supporting footprint rotates around ball-of-foot center in sync with PivotArc progress");
  }
  // Verify no PivotArc is shown on a non-pivot count (beat 0, Bar 1 Count 1)
  await c.ev("window.salsaStudioCapture.seek(0)"); await sleep(250);
  const beat0Arcs = await c.json("window.salsaStudioFootMarkers.pivotArcs()");
  check(beat0Arcs.length === 0, "Non-pivot aerial Step (beat 0): no PivotArc arrow rendered (" + JSON.stringify(beat0Arcs) + ")");
  await press("Leaderboard");
  // count click then arrow keys continue from the clicked count (Leaderboard and Followerboard, multi-bar capture)
  await countThenArrows(c, "leaderboard", 2, 5, "Crossbody Lead Leaderboard");
  await countThenArrows(c, "followerboard", 3, 2, "Crossbody Lead Followerboard");

  // Spot Turn (3 bars) and She Goes, He Goes, She Goes (3 bars) captures + automatic board analysis
  {
    const lowerOpts = await c.json("[...document.querySelectorAll('#capture-figure option')].map(o => o.value)");
    const upperOpts = await c.json("[...document.querySelectorAll('#studio-figure option')].map(o => o.value)");
    const expectedVideo = [
      "BasicStep",
      "Crossbody Lead",
      "Spot Turn",
      "She Goes, He Goes, She Goes",
      "Behind-the-Back Hand Change, Spot Turn",
      "Inside Turn",
    ];
    check(
      JSON.stringify(lowerOpts) === JSON.stringify(expectedVideo) &&
        !lowerOpts.includes("Koordination") && !lowerOpts.includes("Cucaracha") && !lowerOpts.includes("Guapea"),
      "Lower Figure dropdown (#capture-figure) lists ONLY the 6 video-linked figures (" + lowerOpts.join(", ") + ")"
    );
    check(
      upperOpts.includes("Koordination") && upperOpts.includes("Cucaracha") && upperOpts.includes("Guapea"),
      "Upper Salsa Studio menu (#studio-figure) retains non-video figures (" + upperOpts.length + " figures)"
    );

    // Selecting a figure in #capture-figure blurs the select and Space exclusively toggles Play/Stop
    await c.ev("document.querySelector('#capture-figure').focus()");
    await c.set("#capture-figure", "Inside Turn");
    await sleep(300);
    const activeAfterChange = await c.ev("document.activeElement ? document.activeElement.id : ''");
    check(activeAfterChange !== "capture-figure", "Figure dropdown blurs after change (activeElement=" + activeAfterChange + ")");
    const playing0 = (await c.studio()).playing;
    // Even if #capture-figure is focused again, Space must toggle Play/Stop instead of opening the dropdown
    const prevented = await c.ev("(() => { const el = document.querySelector('#capture-figure'); el.focus(); const e = new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true, cancelable: true }); el.dispatchEvent(e); return e.defaultPrevented; })()");
    await sleep(300);
    const playing1 = (await c.studio()).playing;
    await c.ev("(() => { const el = document.querySelector('#capture-figure'); el.dispatchEvent(new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true, cancelable: true })); })()");
    await sleep(300);
    const playing2 = (await c.studio()).playing;
    check(prevented === true && playing1 !== playing0 && playing2 === playing0,
      "Space toggles Play/Stop with preventDefault even when #capture-figure has focus (" + playing0 + " -> " + playing1 + " -> " + playing2 + ")");
  }
    for (const spec of [
    { name: "Spot Turn", id: "spot-turn", bars: 3, moves: "Basic Step|Spot Turn|Basic Step", video: "salsa_spot_turn_gvhmr_video.mp4" },
    { name: "She Goes, He Goes, She Goes", id: "she-goes", bars: 3, moves: "Basic Step|She Goes|He Goes, She Goes", video: "salsa_she_goes_gvhmr_video.mp4" },
    { name: "Behind-the-Back Hand Change, Spot Turn", id: "behind-the-back-spot-turn", bars: 4, moves: "Basic Step|Behind-the-Back Hand Change|Spot Turn|Basic Step", video: "salsa_behind_the_back_gvhmr_video.mp4" },
    { name: "Inside Turn", id: "inside-turn", bars: 4, moves: "Basic Step|Inside Turn|Basic Step|Inside Turn", video: "salsa_inside_turn_gvhmr_video.mp4" },
  ]) {
    await c.set("#capture-figure", spec.name);
    for (let i = 0; i < 100; i++) {
      await sleep(200);
      s = await c.studio();
      if (s.capture && s.capture.state === "ready" && s.captureTake === spec.id) break;
    }
    await sleep(600);
    s = await c.studio();
    check(s.activeFigure === spec.name && s.captureTake === spec.id && s.capture.state === "ready",
      spec.name + ": loaded ready (" + s.activeFigure + ", " + s.captureTake + ")");
    const vw = s.capture.videoWall;
    check(vw && vw.src && vw.src.includes(spec.video), spec.name + ": Video Wall uses " + spec.video + " (" + (vw && vw.src) + ")");
    const lb = await c.json("window.salsaStudioLeaderboard()");
    const fb = await c.json("window.salsaStudioFollowerboard()");
    const mvs = Array.from({ length: spec.bars }, (_, i) => lb.barMoves[String(i + 1)]).join("|");
    check(lb.barCount === spec.bars && fb.barCount === spec.bars && mvs === spec.moves,
      spec.name + ": " + spec.bars + " bars with Moves " + mvs);
    const lDirs = lb.rows.filter(x => x.direction !== "\u2014").length;
    const fDirs = fb.rows.filter(x => x.direction !== "\u2014").length;
    const lTurns = lb.rows.filter(x => typeof x.turn === "number" && x.turn !== 0).length;
    const fTurns = fb.rows.filter(x => typeof x.turn === "number" && x.turn !== 0).length;
    const lPiv = lb.rows.filter(x => typeof x.pivot === "number" && x.pivot !== 0).length;
    const fPiv = fb.rows.filter(x => typeof x.pivot === "number" && x.pivot !== 0).length;
    check(lDirs > 0 && fDirs > 0 && (lTurns + fTurns) > 0 && (lPiv + fPiv) > 0,
      spec.name + ": automatic Direction/Turn/Pivot analysis (L dirs=" + lDirs + " turns=" + lTurns + " piv=" + lPiv + ", F dirs=" + fDirs + " turns=" + fTurns + " piv=" + fPiv + ")");
  }
  // Captured figure footprint & pivot Edit mode + bidirectional board sync + unified ML Learn
  {
    // Return to Standard camera (previous board tests leave camera on Followerboard, which hides floor footprints)
    await c.ev("[...document.querySelectorAll('#camera-bar button.camera-radio')].find(b => b.textContent.trim() === 'Standard').click()");
    await sleep(300);
    await c.set("#capture-figure", "Crossbody Lead");
    for (let i = 0; i < 100; i++) {
      await sleep(200);
      s = await c.studio();
      if (s.capture && s.capture.state === "ready" && s.captureTake === "crossbody-lead") break;
    }
    await sleep(400);
    await c.ev("window.salsaStudioCapture.seek(1.2)");
    await sleep(350);

    // 1. Enable Edit mode on captured video figure
    await c.click("button.edit-toggle");
    await sleep(300);
    const fpInfo = await c.json("window.salsaFootprints");
    const editSt0 = await c.json("window.salsaFootprintEdit.status()");
    const pivotBarVis = await c.visible("#edit-pivot-bar");
    check(fpInfo && fpInfo.editMode === true && fpInfo.count > 0 && editSt0.editMode === true && pivotBarVis,
      "Capture Edit mode active on Crossbody Lead (" + (fpInfo ? fpInfo.count : 0) + " footprints, pivot HUD visible=" + pivotBarVis + ")");

    // 2. Move a captured footprint on the floor via pointer drag
    const beforeScreen = await c.json("window.salsaFootprintsScreen()");
    const targetFp = beforeScreen.find(f => f.dancer === "Leader" && f.x > 40 && f.x < 1380 && f.y > 120 && f.y < 820) || beforeScreen[0];
    await c.ev("(() => {" +
      "const cv = document.querySelector('canvas');" +
      "const x0 = " + targetFp.x + ", y0 = " + targetFp.y + ";" +
      "cv.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, cancelable: true, pointerId: 11, clientX: x0, clientY: y0, buttons: 1 }));" +
      "window.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, cancelable: true, pointerId: 11, clientX: x0 + 42, clientY: y0 - 24, buttons: 1 }));" +
      "window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, cancelable: true, pointerId: 11, clientX: x0 + 42, clientY: y0 - 24, buttons: 0 }));" +
    "})()");
    await sleep(350);
    const afterMove = await c.json("window.salsaFootprintsScreen()");
    const movedFp = afterMove.find(f => f.dancer === targetFp.dancer && f.label === targetFp.label);
    const distMoved = movedFp ? Math.hypot(movedFp.wx - targetFp.wx, movedFp.wz - targetFp.wz) : 0;
    check(distMoved > 0.02, "Capture footprint moved on floor by pointer drag (" + (distMoved * 100).toFixed(1) + " cm)");

    // 3. Rotate the captured footprint via wheel event over the footprint
    const yawBefore = movedFp.yaw;
    await c.ev("(() => {" +
      "const cv = document.querySelector('canvas');" +
      "cv.dispatchEvent(new WheelEvent('wheel', { bubbles: true, cancelable: true, clientX: " + movedFp.x + ", clientY: " + movedFp.y + ", deltaY: 200, deltaMode: 0 }));" +
    "})()");
    await sleep(350);
    const afterRot = await c.json("window.salsaFootprintsScreen()");
    const rotFp = afterRot.find(f => f.dancer === targetFp.dancer && f.label === targetFp.label);
    const dyaw = rotFp ? Math.abs(rotFp.yaw - yawBefore) : 0;
    check(dyaw > 0.1, "Capture footprint rotated on floor (delta yaw " + (dyaw * 180 / Math.PI).toFixed(1) + " deg)");

    // 4. Edit Pivot directly via inline Pivot HUD -> verify bidirectional sync with board + 3D Pivot arc
    await c.click('#edit-pivot-bar button[data-pivot-deg="-180"]');
    await sleep(350);
    const editSt1 = await c.json("window.salsaFootprintEdit.status()");
    const boardAfter = await c.json(targetFp.dancer === "Leader" ? "window.salsaStudioLeaderboard()" : "window.salsaStudioFollowerboard()");
    const syncedRow = boardAfter.rows.find(r => r.pivot === -180);
    check(editSt1.pivotDeg === -180 && !!syncedRow,
      "Inline Pivot edit (-180 deg) synced bidirectionally with " + targetFp.dancer + " board (pivotDeg=" + editSt1.pivotDeg + ", syncedRow=" + (syncedRow ? "B" + syncedRow.bar + "C" + syncedRow.count : "none") + ")");
    await sleep(300);
    const pvDepth = await c.json("window.salsaPivotDepth()");
    check(pvDepth.materialDepthTest === true && pvDepth.depthTested === pvDepth.meshes, "Pivot arc + progress material is depth-tested on the floor like the footprints (material depthTest=" + pvDepth.materialDepthTest + ", drawn meshes " + pvDepth.depthTested + "/" + pvDepth.meshes + ")");

    // 5. Verify Learn button (replaces Speichern) + unified JSON payload + ML status API
    const learnBtnText = await c.ev("document.getElementById('edit-learn-btn').textContent.trim()");
    const payload = JSON.parse(editSt1.payloadJson || "{}");
    const hasUnified = Array.isArray(payload.corrections) && payload.corrections.some(x => x.source === "unified" && x.footprintEdit && x.pivot === -180);
    const mlStatus = await c.ev("fetch('/api/ml/status').then(r => r.ok ? r.json() : null).then(d => d ? d.metrics.sequence_model.pivot_accuracy : -1)");
    check(/^Learn \([1-9]\d*\)$/.test(learnBtnText) && hasUnified && mlStatus > 0.5,
      "Learn button active (" + learnBtnText + "), unified footprint+pivot+board JSON ready, /api/ml/status pivot_accuracy=" + mlStatus);

    // 6. Clean up edits & exit Edit mode
    await c.click("button.edit-reset");
    await sleep(250);
    await c.click("button.edit-toggle");
    await sleep(250);
  }
  c.chrome.proc?.kill?.();
}

if (failures.length) { console.log(failures.length + " check(s) failed"); process.exit(1); }
console.log("all UI checks passed");
process.exit(0);
