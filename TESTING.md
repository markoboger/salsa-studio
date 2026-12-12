# Testing Salsa Studio

## Silent tests

Test runs must never produce audible sound on the development machine.

**Browser checks: always use the headless launcher (muted) and ?silent=1.**

- Start headless Chromium through the shared launcher web/scripts/headless.mjs. It always passes --mute-audio
  (and --autoplay-policy=no-user-gesture-required), both for plain CDP checks (launchMutedChrome) and for
  puppeteer-core (mutedLaunchOptions).
- Open the app with ?silent=1 (silentUrl(url) adds it; chrome.open(url) adds it automatically). In silent mode the
  music master, the metronome bus and the count voice all go through one gain node fixed at 0, so nothing is audible,
  while scheduling and the transport keep running and timing checks still work.
- Alternatively, localStorage['salsa-studio:silent'] = "1" switches silent mode on; ?silent=0 switches it off again.
  Silent mode is never stored in the sound settings (salsa-studio:sound), so the user's mute settings stay as they are.
- The debug hooks window.salsaStudioBand (master, metronome) and window.salsaStudioVoice (masterGain) report the
  output gains as heard, i.e. 0 in silent mode.

ScalaTest itself (Scala.js under Node) has no audio output; no spec creates an AudioContext.
