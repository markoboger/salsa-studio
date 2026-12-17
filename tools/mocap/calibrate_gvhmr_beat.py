"""Beat calibration of the real GVHMR capture: count 1 and seconds per count from the dancers' foot motion.

Leader (on 1, forward basic): the left foot lands forward on 1 and back beside the right foot on 3, the right foot lands
back on 5 and beside the left on 7 (2 and 6 are rock steps in place, 4 and 8 pauses). So every horizontal foot landing
of the leader is 2 counts after the previous one. A least-squares line through the landings gives count 1 and the
seconds per count; the follower's landings and the pelvis period (one forward/back cycle = 8 counts) cross-check it.

Usage: python calibrate_gvhmr_beat.py PEOPLE_DIR TAKE OUT.json [--leader person_0002] [--follower person_0001]
(numpy only; e.g. the RGB MoCap runtime python).
"""
import sys, json, os
import numpy as np

args = sys.argv[1:]
people_dir, take, out = args[:3]
opts = dict(zip(args[3::2], args[4::2]))
leader, follower = opts.get("--leader", "person_0002"), opts.get("--follower", "person_0001")
FPS = 30000 / 1001
MOVING = 0.35          # m/s: horizontal foot speed above which a foot is in the air / travelling
SETTLE = 1.0           # s: the dancers settle into the basic in the first second; landings before are ignored

def load(person):
    J = np.load(os.path.join(people_dir, person, "takes", take, "corrected_initial_joints.npz"))["joints"].astype(float)
    side = J[:, 1] - J[:, 2]; f = np.cross(side, [0, 1, 0]); f[:, 1] = 0
    facing = f.mean(0); facing /= np.linalg.norm(facing)
    return J, facing

def landings(J, joints):
    foot = J[:, joints].mean(1)
    v = np.linalg.norm(np.diff(foot[:, [0, 2]], axis=0), axis=1) * FPS
    v = np.convolve(v, np.ones(3) / 3, mode="same")
    moving = v > MOVING
    return [i / FPS for i in range(1, len(moving)) if moving[i - 1] and not moving[i]]

def period(x, lo, hi):
    x = x - x.mean(); a = np.correlate(x, x, "full")[len(x) - 1:]; a /= a[0]
    i0, i1 = int(lo * FPS), int(hi * FPS)
    i = i0 + int(np.argmax(a[i0:i1])); y0, y1, y2 = a[i - 1], a[i], a[i + 1]
    return (i + 0.5 * (y0 - y2) / (y0 - 2 * y1 + y2)) / FPS     # parabolic peak

JL, fL = load(leader)
events = sorted([(t, "L") for t in landings(JL, [7, 10])] + [(t, "R") for t in landings(JL, [8, 11])])
events = [(t, s) for t, s in events if t >= SETTLE and t <= len(JL) / FPS - 0.2]
dedup = []
for t, s in events:                            # a second landing within 0.25 s is the same step settling, not a new count
    if dedup and t - dedup[-1][0] < 0.25: continue
    dedup.append((t, s))
events = dedup
gap = (JL[:, [7, 10]].mean(1) - JL[:, [8, 11]].mean(1)) @ fL          # > 0: left foot ahead
first = next(k for k, (t, s) in enumerate(events) if s == "L" and gap[int(round(t * FPS))] > 0)   # L forward = count 1
events = events[first:]
counts = np.arange(len(events)) * 2.0          # count positions 0 (= count 1), 2 (= 3), 4 (= 5), ...
times = np.array([t for t, _ in events])
labels = [int(c % 8) + 1 for c in counts]
spc_all, t1_all = np.polyfit(counts, times, 1)
breaks = np.array([l in (1, 5) for l in labels])   # the break steps (forward on 1, back on 5) carry the beat most clearly
spc, t1 = np.polyfit(counts[breaks], times[breaks], 1)
res = times - (t1 + counts * spc)
by_count = {c: round(float(np.mean([r for r, l in zip(res, labels) if l == c])), 3) for c in (1, 3, 5, 7)}
bars = [(round(float(times[k]), 3), round(float(times[k + 4] - times[k]) / 8, 4)) for k in range(0, len(times) - 4, 4)]

JF, fF = load(follower)
fol = [t for t in landings(JF, [8, 11]) if t >= SETTLE]                # follower's right foot: back on 1, closes on 3
grid = lambda t: (t - t1) / spc
fol_res = [t - (t1 + round(grid(t) / 2) * 2 * spc) for t in fol if round(grid(t)) % 8 in (0, 2)]
pel_period = {}
for name, J, f in (("leader", JL, fL), ("follower", JF, fF)):
    d = (J[:, 0] - J[:, 0].mean(0)) @ f
    d = d - np.convolve(d, np.ones(91) / 91, mode="same")
    pel_period[name] = round(float(period(d[45:-45], 1.8, 3.2)), 4)

result = {
    "method": "leader foot landings (L fwd = 1, L close = 3, R back = 5, R close = 7), least squares",
    "fps": FPS, "landings": [[round(t, 3), s, l] for (t, s), l in zip(events, labels)],
    "allLandingsFit": {"firstCountAt": round(float(t1_all), 3), "secondsPerCount": round(float(spc_all), 4),
                       "bpm": round(60 / float(spc_all), 1)},
    "binding": "break steps (counts 1 and 5) fit",
    "firstCountAt": round(float(t1), 3), "secondsPerCount": round(float(spc), 4), "bpm": round(60 / float(spc), 1),
    "residualRmsSeconds": round(float(np.sqrt(np.mean(res ** 2))), 3),
    "breakStepResidualRmsSeconds": round(float(np.sqrt(np.mean(res[breaks] ** 2))), 3),
    "barsInClip": int((((len(JL) - 1) / FPS) - t1) // (8 * spc)),
    "residualMeanByCount": by_count,
    "barStartsAndSecondsPerCount": bars,
    "driftSecondsPerCountPerBar": round(float(np.polyfit(range(len(bars)), [b[1] for b in bars], 1)[0]), 4) if len(bars) > 1 else 0.0,
    "followerRightFootOffsetMedianSeconds": round(float(np.median(fol_res)), 3) if fol_res else None,
    "pelvisCycleSeconds": pel_period, "pelvisCycleSecondsPerCount": {k: round(v / 8, 4) for k, v in pel_period.items()},
    "previousStandInGuess": {"firstCountAt": 1.2, "secondsPerCount": 0.434, "bpm": round(60 / 0.434, 1)},
}
json.dump(result, open(out, "w"), indent=2)
print(json.dumps({k: v for k, v in result.items() if k != "landings"}, indent=1))
