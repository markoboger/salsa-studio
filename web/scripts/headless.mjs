// Shared launcher for browser checks of Salsa Studio. Every check must be silent:
// Chromium is always started with --mute-audio, and pages are opened with ?silent=1, which forces the app's
// music, metronome and count-voice outputs to gain 0 (see salsa.engine.music.SilentMode).
//
// Usage from a check script (plain CDP, no dependencies):
//   import { launchMutedChrome, silentUrl } from "<repo>/web/scripts/headless.mjs";
//   const chrome = await launchMutedChrome({ port: 9350 });
//   await chrome.open(silentUrl("http://[::1]:5173/"));
//   ... drive the page over chrome.send(...) ...
//   chrome.close();
//
// Usage from puppeteer-core:
//   import { mutedLaunchOptions, silentUrl } from "<repo>/web/scripts/headless.mjs";
//   const browser = await puppeteer.launch(mutedLaunchOptions());
//   await page.goto(silentUrl("http://[::1]:5173/"));
//
// Command line: node web/scripts/headless.mjs [port]   starts a muted headless Chromium and prints its CDP port.
import { spawn } from "node:child_process";
import { mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

export const CHROME = process.env.SALSA_CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
export const APP_URL = "http://[::1]:5173/";

/** Flags every browser check uses: headless, audio muted, autoplay allowed so Play can be driven from script. */
export const mutedArgs = Object.freeze([
  "--headless=new",
  "--mute-audio",
  "--autoplay-policy=no-user-gesture-required",
  "--no-first-run",
  "--no-default-browser-check",
]);

/** Adds silent=1 to a URL (keeps other query parameters and the hash). */
export function silentUrl(url = APP_URL) {
  const u = new URL(url);
  u.searchParams.set("silent", "1");
  return u.toString();
}

/** Launch options for puppeteer-core that always include the muted flags. */
export function mutedLaunchOptions({ extraArgs = [], executablePath = CHROME } = {}) {
  const extra = extraArgs.filter((a) => a !== "--mute-audio");
  return { executablePath, headless: "new", args: [...mutedArgs, ...extra] };
}

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

/** Starts headless Chromium with --mute-audio and a remote debugging port, and returns a small CDP client for its page. */
export async function launchMutedChrome({ port = 9350, profile, extraArgs = [], width = 1400, height = 900 } = {}) {
  const dir = profile ?? mkdtempSync(join(tmpdir(), "salsa-headless-"));
  const args = [...mutedArgs, "--remote-debugging-port=" + port, "--user-data-dir=" + dir,
    "--window-size=" + width + "," + height, ...extraArgs.filter((a) => a !== "--mute-audio"), "about:blank"];
  const proc = spawn(CHROME, args, { stdio: "ignore" });
  let targets = [];
  for (let i = 0; i < 100; i++) {
    try {
      targets = await (await fetch("http://127.0.0.1:" + port + "/json")).json();
      if (targets.some((t) => t.type === "page")) break;
    } catch {}
    await sleep(100);
  }
  const page = targets.find((t) => t.type === "page");
  if (!page) { proc.kill(); throw new Error("headless Chromium did not start on port " + port); }
  const ws = new WebSocket(page.webSocketDebuggerUrl);
  await new Promise((res, rej) => { ws.onopen = res; ws.onerror = rej; });
  let id = 0;
  const pending = new Map();
  const listeners = [];
  ws.onmessage = (e) => {
    const d = JSON.parse(e.data);
    if (d.id && pending.has(d.id)) { pending.get(d.id)(d); pending.delete(d.id); }
    else listeners.forEach((l) => l(d));
  };
  const send = (method, params = {}) => new Promise((res) => { const i = ++id; pending.set(i, res); ws.send(JSON.stringify({ id: i, method, params })); });
  await send("Runtime.enable");
  await send("Page.enable");
  return {
    proc, port, profile: dir, args, send,
    onEvent(l) { listeners.push(l); },
    /** Opens a URL, always with ?silent=1. */
    async open(url = APP_URL) { return send("Page.navigate", { url: silentUrl(url) }); },
    /** Evaluates an expression in the page and returns its value. */
    async evaluate(expression) {
      const r = await send("Runtime.evaluate", { expression, returnByValue: true, awaitPromise: true });
      if (r.result?.exceptionDetails) throw new Error(JSON.stringify(r.result.exceptionDetails).slice(0, 500));
      return r.result?.result?.value;
    },
    close() { try { ws.close(); } catch {} proc.kill(); },
  };
}

if (process.argv[1] && import.meta.url === new URL("file://" + process.argv[1]).href) {
  const port = Number(process.argv[2] || 9350);
  const chrome = await launchMutedChrome({ port });
  console.log("muted headless Chromium on CDP port " + chrome.port + "; open " + silentUrl());
}
