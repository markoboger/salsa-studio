# Salsa Studio

Define salsa figures (positions, hand holds, steps, later turns) in an embedded **Scala 3 DSL** and watch two
dancers animate in 3D in the browser. Pure **Scala.js** + **Three.js**, no backend.

## Modules

| sbt project | Folder | Content |
|---|---|---|
| `dsl` | `modules/dsl` | AST (positions, hand holds, steps, timing), DSL syntax, validation, Timeline compiler |
| `figures` | `modules/figures` | The figures as plain `.scala` values. **This is the module you edit live.** |
| `engine` | `modules/engine` | Beat clock, click scheduling, timeline player/interpolation, body solver (IK seam), sessionStorage codec |
| `web` | `modules/web` | Three.js facades, scene, mannequins, Web Audio click track, UI, entry point |
| – | `web/` | Vite app (`index.html`, `vite.config.js` with `@scala-js/vite-plugin-scalajs`, `three`) |
| – | `assets/` | Local-only models/animations. `*.glb`/`*.fbx` are git-ignored (Mixamo assets are never committed). |

## The DSL

Figures are written from the leader's point of view, one slot per count. The follower is derived from the
position (mirrored when facing each other, parallel in Cuddle, Sweetheart and the Shadow positions).

```scala
import salsa.dsl.*
import salsa.dsl.Position.*

val frontBasic = figure("front basic", Closed)(LF.forward, RF.replace, LF.close, pause) // counts 1-4
val backBasic  = figure("back basic", Closed)(RF.back, LF.replace, RF.close, pause)     // counts 5-8
val basic      = (frontBasic andThen backBasic).named("basic")

val basicOpen  = basic.in(Open)                               // default hold: LeftRight
val cuddle     = basic.in(Cuddle)                             // side by side, facing the same way, close embrace
val longer     = basic.repeat(4)
```

`Timeline.compile(figure, Timing.On1 | Timing.On2)` validates the figure and produces one frame per beat with
target foot positions, weight and facing for both dancers. On2 shifts the step pattern by one count (breaks
on 2 and 6). Validation errors are explicit, e.g.

```
Figure 'half' spans 4 counts; a figure must fill whole 8-counts (add 4 counts or pauses).
Figure 'stomp', bar 1, count 2: the leader steps Left.Close but the weight is already on the Left foot. ...
```

## Setup

Requirements: JDK 17+ (21 recommended), sbt 1.11, Node 20+.

```bash
sbt test                 # all ScalaTest/ScalaCheck suites (run on Node via Scala.js)
cd web && npm ci         # three, vite, the Scala.js Vite plugin
npm run build            # production build (runs sbt web/fullLinkJS) -> web/dist
```

## Live editing

Run two terminals:

```bash
sbt ~web/fastLinkJS      # terminal 1, repo root: recompiles + relinks on every save
cd web && npm run dev    # terminal 2: Vite dev server, http://localhost:5173
```

Edit `modules/figures/src/main/scala/salsa/figures/Figures.scala` in Cursor / VS Code with Metals. On save
sbt relinks, Vite reloads the page, and camera position, playback position, tempo, timing and the selected
figure are restored from `sessionStorage`. Audio needs one click on **Play** after a reload (browser rule).

## Milestone 1 (this version)

* Two stylised mannequins from Three.js primitives (leader blue, follower red) in an Object3D hierarchy with
  Mixamo joint names (`Hips`, `Spine`, `LeftUpLeg`, `LeftLeg`, `LeftFoot`, ...) so a GLB rig can replace them.
* Basic step (forward/back basic) on 1-2-3 / 5-6-7 with pauses on 4 and 8, On1/On2, follower mirrored,
  feet follow the timeline with a small lift, pelvis follows the weight, analytic two-bone legs.
* Floor grid with the slot line, OrbitControls camera, hemisphere + directional light.
* Oscillator click track (Web Audio, accents on 1 and 5), the AudioContext clock is the master clock, count display.
* Play/Pause, BPM slider 80–220 (default 180), presets "Practice 120" and "Salsa 180", On1/On2 and figure selection.

## Roadmap

* **Milestone 2 – hand holds and arms:** hand targets from the holds, arm IK (two-bone, later CCD/FABRIK) that
  keeps the dancers' hands coupled; more positions (cross-hand, shadow) in the scene.
* **Milestone 3 – turns:** right/left turns, cross-body lead, turn signals in the DSL; yaw tracks in the timeline.
* **Milestone 4 – characters:** load GLB/VRM characters with a Mixamo skeleton from `assets/` (never committed),
  retarget the engine pose onto the rig, blend with Mixamo clips.
* **Milestone 5 – music:** play real tracks with tempo control (time-stretch via WASM), beat grid alignment,
  clave/conga patterns, optional in-browser text notation for quick sketches; deployment to GitHub Pages.
