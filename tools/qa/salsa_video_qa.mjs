#!/usr/bin/env node
// Reusable Salsa Studio Video & Mocap QA Suite
// Usage: node tools/qa/salsa_video_qa.mjs [--url=http://localhost:5178/] [--static-only] [--batch-size=35] [--out=tools/qa/last_qa_report.json]

import { readFileSync, existsSync, writeFileSync, mkdirSync } from "node:fs";
import { join, dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { execFileSync } from "node:child_process";
import { launchMutedChrome } from "../../web/scripts/headless.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const REPO = resolve(__dirname, "../..");
const args = Object.fromEntries(process.argv.slice(2).map((a) => { const m = a.match(/^--([^=]+)(?:=(.*))?$/); return m ? [m[1], m[2] ?? "true"] : [a, "true"]; }));
const APP_URL = args.url || "http://localhost:5178/";
const STATIC_ONLY = args["static-only"] === "true";
const BATCH_SIZE = Number(args["batch-size"] || 25);
const CDP_PORT = Number(args.port || 9370);
const OUT_PATH = args.out ? resolve(REPO, args.out) : join(__dirname, "last_qa_report.json");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

function inspectGlb(path) {
  const buf = readFileSync(path);
  if (buf.length < 20) return { ok: false, error: "file too small" };
  const magic = buf.subarray(0, 4).toString("ascii");
  if (magic !== "glTF") return { ok: false, error: "bad GLB magic: " + magic };
  const chunkLen = buf.readUInt32LE(12);
  const gltf = JSON.parse(buf.subarray(20, 20 + chunkLen).toString("utf8"));
  const nodes = (gltf.nodes || []).map((n) => n.name || "");
  const meshes = (gltf.meshes || []).map((m) => m.name || "");
  const accessors = gltf.accessors || [];
  const anims = {};
  for (const a of gltf.animations || []) {
    let maxT = 0;
    for (const s of a.samplers || []) {
      const acc = accessors[s.input];
      if (acc && acc.max && acc.max.length > 0) maxT = Math.max(maxT, acc.max[0]);
    }
    anims[a.name || ""] = maxT;
  }
  const hasLeader = nodes.includes("Leader");
  const hasFollower = nodes.includes("Follower");
  const hasLeaderAnim = "LeaderCapture" in anims;
  const hasFollowerAnim = "FollowerCapture" in anims;
  const footBones = nodes.filter((n) => /LeftFoot|RightFoot|LeftToeBase|RightToeBase/.test(n));
  const maxAnimDur = Object.values(anims).length ? Math.max(...Object.values(anims)) : 0;
  return { ok: hasLeader && hasFollower && hasLeaderAnim && hasFollowerAnim && footBones.length >= 4 && maxAnimDur > 0, hasLeader, hasFollower, hasLeaderAnim, hasFollowerAnim, footBoneCount: footBones.length, meshCount: meshes.length, maxAnimDur };
}

function ffprobeVideo(path) {
  try {
    const out = execFileSync("ffprobe", ["-v", "error", "-select_streams", "v:0", "-show_entries", "stream=nb_frames,r_frame_rate,duration:format=duration", "-of", "json", path], { encoding: "utf8" });
    const d = JSON.parse(out);
    const st = (d.streams && d.streams[0]) || {};
    const fmt = d.format || {};
    const [num, den] = String(st.r_frame_rate || "30/1").split("/").map(Number);
    return { ok: true, nbFrames: Number(st.nb_frames || 0), fps: den ? num / den : 30, duration: Number(st.duration || fmt.duration || 0) };
  } catch (e) {
    return { ok: false, error: String(e.message || e) };
  }
}

function runStaticAudit() {
  const failures = [];
  const warnings = [];
  const summary = { lod6: 0, promptHmr: 0, gvhmr: 0 };
  const takes = [["basic","salsa_basic"],["crossbody-lead","salsa_crossbody_lead"],["spot-turn","salsa_spot_turn"],["she-goes","salsa_she_goes"],["behind-the-back-spot-turn","salsa_behind_the_back"],["inside-turn","salsa_inside_turn"]];
  for (const [tid, stem] of takes) {
    summary.lod6++;
    const mp4 = join(REPO, "web/public/mocap", stem + "_gvhmr_video.mp4");
    const m4a = join(REPO, "web/public/mocap", stem + "_gvhmr_audio.m4a");
    if (!existsSync(mp4)) failures.push({ clip: tid, check: "mp4_exists", detail: mp4 });
    if (!existsSync(m4a)) failures.push({ clip: tid, check: "m4a_exists", detail: m4a });
    const vp = existsSync(mp4) ? ffprobeVideo(mp4) : { ok: false };
    if (!vp.ok) failures.push({ clip: tid, check: "mp4_ffprobe", detail: vp.error });
    for (const variant of ["flowhmr", "prompthmr", "gvhmr"]) {
      const glb = join(REPO, "web/public/mocap", stem + "_" + variant + "_smplx_clothed.glb");
      if (!existsSync(glb)) { failures.push({ clip: tid, check: "glb_" + variant + "_exists", detail: glb }); continue; }
      const info = inspectGlb(glb);
      if (!info.ok) failures.push({ clip: tid, check: "glb_" + variant + "_integrity", detail: info });
      if (vp.ok && Math.abs(info.maxAnimDur - vp.duration) > 0.25) failures.push({ clip: tid, check: "glb_" + variant + "_duration_vs_mp4", detail: { glbDur: info.maxAnimDur, mp4Dur: vp.duration } });
    }
  }
  const pIdx = JSON.parse(readFileSync(join(REPO, "web/public/mocap/training_prompthmr/index.json"), "utf8")).clips || {};
  for (const [cid, e] of Object.entries(pIdx)) {
    summary.promptHmr++;
    const glb = join(REPO, "web/public", e.asset);
    if (!existsSync(glb)) { failures.push({ clip: cid, check: "prompthmr_glb_exists", detail: e.asset }); continue; }
    const info = inspectGlb(glb);
    if (!info.ok) failures.push({ clip: cid, check: "prompthmr_glb_integrity", detail: info });
    if (!(e.durationSeconds > 0) || !(e.fps > 0)) failures.push({ clip: cid, check: "prompthmr_meta", detail: { dur: e.durationSeconds, fps: e.fps } });
    if (Math.abs(info.maxAnimDur - e.durationSeconds) > 0.2) failures.push({ clip: cid, check: "prompthmr_glb_vs_index_dur", detail: { glbDur: info.maxAnimDur, indexDur: e.durationSeconds } });
    if (typeof e.startSec !== "number" || typeof e.endSec !== "number" || !(e.endSec > e.startSec)) {
      failures.push({ clip: cid, check: "prompthmr_start_end", detail: { startSec: e.startSec, endSec: e.endSec } });
    } else {
      const span = e.endSec - e.startSec;
      const diff = Math.abs(span - e.durationSeconds);
      if (diff > 0.5) failures.push({ clip: cid, check: "prompthmr_span_vs_dur", detail: { span, dur: e.durationSeconds, diff } });
      else if (diff > 0.2) warnings.push({ clip: cid, check: "prompthmr_span_vs_dur_warn", detail: { span: +span.toFixed(4), dur: e.durationSeconds, diff: +diff.toFixed(4) } });
    }
  }
  const gIdxPath = join(REPO, "web/public/mocap/training/index.json");
  const gIdx = existsSync(gIdxPath) ? (JSON.parse(readFileSync(gIdxPath, "utf8")).clips || {}) : {};
  for (const [cid, e] of Object.entries(gIdx)) {
    summary.gvhmr++;
    const glb = join(REPO, "web/public", e.asset);
    if (!existsSync(glb)) { failures.push({ clip: cid, check: "gvhmr_glb_exists", detail: e.asset }); continue; }
    const info = inspectGlb(glb);
    if (!info.ok) failures.push({ clip: cid, check: "gvhmr_glb_integrity", detail: info });
    if (Math.abs(info.maxAnimDur - e.durationSeconds) > 0.25) failures.push({ clip: cid, check: "gvhmr_glb_vs_index_dur", detail: { glbDur: info.maxAnimDur, indexDur: e.durationSeconds } });
  }
  for (const cid of Object.keys(pIdx)) {
    if ((cid.startsWith("yt:K9jNJCZ420E:") || cid.startsWith("yt:ekuRErhF_l4:")) && !gIdx[cid]) {
      warnings.push({ clip: cid, check: "missing_from_gvhmr_index", detail: "present in PromptHMR only" });
    }
  }
  return { summary, failures, warnings };
}

async function runBrowserAudit() {
  const chrome = await launchMutedChrome({ port: CDP_PORT });
  const consoleErrors = [];
  const pageExceptions = [];
  chrome.onEvent((e) => {
    if (e.method === "Runtime.exceptionThrown") pageExceptions.push(e.params.exceptionDetails?.text || JSON.stringify(e.params));
    if (e.method === "Runtime.consoleAPICalled" && e.params.type === "error") {
      const msg = (e.params.args || []).map((a) => a.value || a.description || "").join(" ");
      if (!msg.includes("youtube.com") && !msg.includes("ytimg.com")) consoleErrors.push(msg);
    }
  });
  const clipResults = [];
  const stressResults = {};
  async function openFresh() {
    await chrome.open(APP_URL);
    for (let i = 0; i < 60; i++) {
      await sleep(150);
      const ready = await chrome.evaluate("Boolean(window.salsaStudio && window.salsaStudio.figureMenu && window.salsaStudio.figureMenu.options.length > 200)");
      if (ready) break;
    }
    await sleep(300);
  }
  async function selectFigureMenu(opt) {
    return chrome.evaluate("(() => { const sel = [...document.querySelectorAll('select')].find(s => [...s.options].some(o => o.value.startsWith('yt:'))); if (!sel) return null; sel.value = " + JSON.stringify(opt) + "; sel.dispatchEvent(new Event('change')); return sel.value; })()");
  }
  // The selection is applied on the next animation frame, so right after a menu change the state can still be the
  // previous clip's "ready". Wait until the studio actually shows the requested option before judging its state.
  async function waitSelectionApplied(opt, timeoutMs = 8000) {
    const start = Date.now();
    const expr = "(() => { const s = window.salsaStudio; return { yt: (s.youtube && s.youtube.clip) || '', menu: s.figureMenu.value, active: s.activeFigure || '' }; })()";
    while (Date.now() - start < timeoutMs) {
      const v = await chrome.evaluate(expr);
      const ok = opt.startsWith("yt:") ? v.yt === opt : v.yt === "" && (v.menu === opt || v.active === opt);
      if (ok) return true;
      await sleep(100);
    }
    return false;
  }

  async function waitCaptureReady(timeoutMs = 8000) {
    const start = Date.now();
    while (Date.now() - start < timeoutMs) {
      const st = await chrome.evaluate("window.salsaStudio.capture.state");
      if (st === "ready" || st === "hidden" || st === "missing") return st;
      await sleep(100);
    }
    return "timeout";
  }
  async function inspectClipState(opt) {
    return chrome.evaluate("(() => { const s = window.salsaStudio; const fp = window.salsaFootprints; const items = (fp && Array.isArray(fp.items)) ? fp.items : []; let badCoords = 0; for (const it of items) { const x = it.x ?? (it.pos && it.pos.x) ?? 0; const z = it.z ?? (it.pos && it.pos.z) ?? 0; if (!Number.isFinite(x) || !Number.isFinite(z)) badCoords++; } return { opt: " + JSON.stringify(opt) + ", model: s.capture.model, state: s.capture.state, error: s.capture.error || '', asset: s.capture.asset || '', capVis: Boolean(s.capture.visible), capVisibleScenes: s.capture.visibleScenes ?? null, capLoadedCount: (s.capture.loadedAssets || []).length, smplxVis: Boolean(s.smplxClothed && s.smplxClothed.visible), manVis: Boolean(s.leaderShown || s.followerShown), fpCount: fp ? fp.count : -1, badCoords, pos: s.capture.position ?? 0, clipTime: s.capture.clipTime ?? 0, wallVis: Boolean(s.capture.videoWall && s.capture.videoWall.visible), wallErr: (s.capture.videoWall && s.capture.videoWall.error) || '', ytVis: Boolean(s.youtube && s.youtube.visible), ytClip: (s.youtube && s.youtube.clip) || '', ytReady: Boolean(s.youtube && s.youtube.ready), ytStart: (s.youtube && s.youtube.startSec) ?? 0, ytEnd: (s.youtube && s.youtube.endSec) ?? 0, ytTarget: (s.youtube && s.youtube.targetTime) ?? null, ytCurr: (s.youtube && s.youtube.currentTime) ?? null }; })()");
  }
  try {
    await openFresh();
    const allOptions = await chrome.evaluate("window.salsaStudio.figureMenu.options");
    console.error("[QA] Discovered " + allOptions.length + " clips in figureMenu");
    for (let i = 0; i < allOptions.length; i++) {
      if (i > 0 && i % BATCH_SIZE === 0) await openFresh();
      const opt = allOptions[i];
      console.error("[QA] " + (i + 1) + "/" + allOptions.length + " " + opt);
      await selectFigureMenu(opt);
      const applied = await waitSelectionApplied(opt);
      let st = await waitCaptureReady(8000);
      await sleep(100);
      let info = await inspectClipState(opt);
      // a clip whose GLB is still loading gets more time (slow disk / cold cache) before it counts as a failure
      for (let retry = 0; retry < 3 && info.state === "loading"; retry++) {
        await sleep(2000);
        st = await waitCaptureReady(8000);
        info = await inspectClipState(opt);
      }
      const errs = [];
      if (!applied) errs.push("selection_not_applied");
      const isYt = opt.startsWith("yt:");
      const isBasic = opt === "BasicStep";
      if (isBasic) { if (!info.smplxVis && !info.capVis) errs.push("no_dancer_visible"); }
      else { if (st !== "ready") errs.push("capture_state:" + st + (info.error ? "(" + info.error + ")" : "")); if (!info.capVis) errs.push("capture_not_visible"); }
      if (info.capVis && info.smplxVis) errs.push("lingering_smplx_with_capture");
      if ((info.capVis || info.smplxVis) && info.manVis) errs.push("lingering_mannequin");
      if (info.capVisibleScenes !== null && info.capVis && info.capVisibleScenes !== 1) errs.push("visible_scenes:" + info.capVisibleScenes);
      if (!(info.fpCount > 0)) errs.push("missing_footprints:" + info.fpCount);
      if (info.badCoords > 0) errs.push("nan_footprints:" + info.badCoords);
      if (isYt) {
        if (!info.ytVis || info.ytClip !== opt) errs.push("yt_mismatch:" + info.ytClip);
        if (!(info.ytEnd > info.ytStart)) errs.push("yt_bad_range:" + info.ytStart + ".." + info.ytEnd);
      } else {
        if (!info.wallVis) errs.push("video_wall_hidden");
        if (info.wallErr) errs.push("video_wall_err:" + info.wallErr);
      }
      clipResults.push({ opt, ok: errs.length === 0, errs, fpCount: info.fpCount, capLoadedCount: info.capLoadedCount, state: info.state });
    }
    // Stress 1: BasicStep (switches to smplx-clothed) -> Extra clips
    await openFresh();
    await selectFigureMenu("BasicStep");
    await sleep(400);
    const smplxExtraChecks = [];
    for (const extraOpt of ["yt:dance_dojo_on1:01", "yt:library_of_dance_more:ats"]) {
      await selectFigureMenu(extraOpt);
      await waitCaptureReady(8000);
      await sleep(300);
      const st = await inspectClipState(extraOpt);
      const errs = [];
      if (st.capVis && st.smplxVis) errs.push("lingering_smplx_mannequins");
      if (!(st.fpCount > 0)) errs.push("missing_footprints:" + st.fpCount);
      if (st.state !== "ready") errs.push("state:" + st.state);
      smplxExtraChecks.push({ opt: extraOpt, model: st.model, capVis: st.capVis, smplxVis: st.smplxVis, fpCount: st.fpCount, ok: errs.length === 0, errs });
    }
    stressResults.smplxToExtraClip = smplxExtraChecks;
    // Stress 2: Rapid clip switching
    await openFresh();
    const rapidList = ["yt:K9jNJCZ420E:05", "yt:ekuRErhF_l4:10", "yt:dance_dojo_on1:10", "yt:library_of_dance_more:chc", "Crossbody Lead", "yt:dance_dojo_on1:02"];
    for (const opt of rapidList) { await selectFigureMenu(opt); await sleep(40); }
    await waitCaptureReady(8000);
    await sleep(600);
    const rapidFinal = await inspectClipState(rapidList[rapidList.length - 1]);
    const rapidErrs = [];
    if (rapidFinal.state !== "ready") rapidErrs.push("state:" + rapidFinal.state);
    if (!rapidFinal.asset.includes("02_i0rQ3YlkgDw")) rapidErrs.push("wrong_asset:" + rapidFinal.asset);
    if (rapidFinal.capVis && rapidFinal.smplxVis) rapidErrs.push("lingering_smplx");
    if (rapidFinal.capVisibleScenes !== null && rapidFinal.capVisibleScenes !== 1) rapidErrs.push("visible_scenes:" + rapidFinal.capVisibleScenes);
    if (!(rapidFinal.fpCount > 0)) rapidErrs.push("missing_footprints:" + rapidFinal.fpCount);
    stressResults.rapidSwitch = { ok: rapidErrs.length === 0, errs: rapidErrs, final: { asset: rapidFinal.asset, state: rapidFinal.state, capVisibleScenes: rapidFinal.capVisibleScenes, fpCount: rapidFinal.fpCount } };
    // Stress 3: Playback + clip-switch clock reset & sync
    await openFresh();
    const syncSamples = [];
    for (const cid of ["yt:K9jNJCZ420E:02", "yt:dance_dojo_on1:01", "yt:library_of_dance_more:ats"]) {
      await selectFigureMenu(cid);
      await waitCaptureReady(8000);
      await sleep(900);
      const startPos = await chrome.evaluate("window.salsaStudio.capture.position ?? 0");
      await chrome.evaluate("if (!window.salsaStudio.playing) window.dispatchEvent(new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true }));");
      let maxAbsDrift = 0;
      let driftChecks = 0;
      for (let k = 0; k < 5; k++) {
        await sleep(500);
        const s = await chrome.evaluate("(() => { const y = window.salsaStudio.youtube; return { ready: y.ready, target: y.targetTime, curr: y.currentTime }; })()");
        if (s.ready && Number.isFinite(s.target) && Number.isFinite(s.curr)) { maxAbsDrift = Math.max(maxAbsDrift, Math.abs(s.curr - s.target)); driftChecks++; }
      }
      await chrome.evaluate("if (window.salsaStudio.playing) window.dispatchEvent(new KeyboardEvent('keydown', { key: ' ', code: 'Space', bubbles: true }));");
      await sleep(200);
      const errs = [];
      if (startPos > 0.5) errs.push("clock_not_reset_on_switch:" + startPos.toFixed(2));
      if (driftChecks > 0 && maxAbsDrift > 0.5) errs.push("high_sync_drift:" + maxAbsDrift.toFixed(2) + "s");
      syncSamples.push({ cid, startPos: +startPos.toFixed(2), maxAbsDrift: +maxAbsDrift.toFixed(3), driftChecks, ok: errs.length === 0, errs });
    }
    stressResults.playbackSync = syncSamples;
  } finally {
    chrome.close();
  }
  return { totalClips: clipResults.length, passedClips: clipResults.filter((r) => r.ok).length, failedClips: clipResults.filter((r) => !r.ok), stressResults, consoleErrors, pageExceptions };
}

const staticReport = runStaticAudit();
console.log("=== STATIC AUDIT ===");
console.log("Checked: " + staticReport.summary.lod6 + " LoD-6 takes, " + staticReport.summary.promptHmr + " PromptHMR clips, " + staticReport.summary.gvhmr + " GVHMR clips");
console.log("Failures: " + staticReport.failures.length + ", Warnings: " + staticReport.warnings.length);
for (const f of staticReport.failures.slice(0, 20)) console.log("  FAIL:", JSON.stringify(f));
for (const w of staticReport.warnings.slice(0, 20)) console.log("  WARN:", JSON.stringify(w));

let browserReport = null;
if (!STATIC_ONLY) {
  browserReport = await runBrowserAudit();
  console.log("\n=== BROWSER AUDIT (ALL CLIPS) ===");
  console.log("Clips: " + browserReport.passedClips + "/" + browserReport.totalClips + " passed (" + browserReport.failedClips.length + " failed)");
  for (const f of browserReport.failedClips.slice(0, 30)) console.log("  CLIP FAIL:", JSON.stringify(f));
  console.log("Stress — smplxToExtraClip:", JSON.stringify(browserReport.stressResults.smplxToExtraClip));
  console.log("Stress — rapidSwitch:", JSON.stringify(browserReport.stressResults.rapidSwitch));
  console.log("Stress — playbackSync:", JSON.stringify(browserReport.stressResults.playbackSync));
  console.log("Console errors: " + browserReport.consoleErrors.length + ", Page exceptions: " + browserReport.pageExceptions.length);
}
mkdirSync(dirname(OUT_PATH), { recursive: true });
writeFileSync(OUT_PATH, JSON.stringify({ timestamp: new Date().toISOString(), staticReport, browserReport }, null, 2));
console.log("Report saved to " + OUT_PATH);
const anyFail = staticReport.failures.length > 0 || (browserReport && (browserReport.failedClips.length > 0 || browserReport.consoleErrors.length > 0 || browserReport.pageExceptions.length > 0 || browserReport.stressResults.smplxToExtraClip.some((x) => !x.ok) || !browserReport.stressResults.rapidSwitch.ok || browserReport.stressResults.playbackSync.some((x) => !x.ok)));
process.exit(anyFail ? 1 : 0);