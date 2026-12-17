"""Beat calibration of a GVHMR take from its music: tempo and beat grid from the source audio, count 1 from the leader.

The Basic Step's foot-landing fit (calibrate_gvhmr_beat.py) assumes a foot landing every 2 counts; figures with other
footwork (Crossbody Lead: the couple swaps sides with a half turn per bar) break it. Here the tempo and the beat grid
come from the take's music: a spectral-flux onset envelope of the audio, scored by a comb of beats over tempo and
phase. Count 1 is the beat on which the leader's left foot steps forward in his own facing (on 1, both figures start
with the leader's forward break); the per-beat table of the leader's feet and facing is printed and stored so the
choice can be checked.

Usage: python calibrate_audio_beat.py AUDIO.m4a PEOPLE_DIR TAKE OUT.json [--leader person_0001] [--bpm-range 170 215]
(numpy + ffmpeg on PATH; e.g. the RGB MoCap runtime python).
"""
import sys, os, json, subprocess
import numpy as np

args = sys.argv[1:]
audio, people_dir, take, out = args[:4]
opts = dict(zip(args[4::2], args[5::2]))
leader = opts.get("--leader", "person_0001")
FPS, SR, HOP, WIN = 30000 / 1001, 22050, 256, 1024
FR = SR / HOP

raw = subprocess.run(["ffmpeg", "-v", "error", "-i", audio, "-ac", "1", "-ar", str(SR), "-f", "f32le", "-"],
                     capture_output=True, check=True).stdout
x = np.frombuffer(raw, dtype=np.float32).astype(float)
frames = np.lib.stride_tricks.sliding_window_view(x, WIN)[::HOP] * np.hanning(WIN)
S = np.log1p(100 * np.abs(np.fft.rfft(frames, axis=1)))
flux = np.maximum(0, np.diff(S, axis=0)).sum(1)
flux = np.maximum(flux - np.convolve(flux, np.ones(16) / 16, mode="same"), 0)
length = len(x) / SR

best = (0.0, 0.0, 0.0)
for bpm in np.arange(170, 215, 0.05):
    spb = 60 / bpm
    for ph in np.arange(0, spb, 0.002):
        idx = ((ph + np.arange(0, length - 0.2, spb)) * FR).round().astype(int)
        idx = idx[idx < len(flux)]
        v = flux[idx].mean()
        if v > best[0]:
            best = (v, bpm, ph)
_, bpm, phase = best
spc = 60 / bpm

J = np.load(os.path.join(people_dir, leader, "takes", take, "corrected_initial_joints.npz"))["joints"].astype(float)
side = J[:, 1] - J[:, 2]; f = np.cross(side, [0, 1, 0]); f[:, 1] = 0; f /= np.linalg.norm(f, axis=1, keepdims=True)
L = J[:, [7, 10]].mean(1)
table, forward = [], []
prev = None
for k in range(int((len(J) / FPS - phase) / spc) + 1):
    t = phase + k * spc; i = min(len(J) - 1, int(round(t * FPS)))
    move = 0.0 if prev is None else float(np.linalg.norm((L[i] - L[prev])[[0, 2]]))
    # the left foot's step along the leader's own facing since the previous beat
    step = 0.0 if prev is None else float((L[i] - L[prev]) @ f[i])
    yaw = float(np.degrees(np.arctan2(f[i, 0], f[i, 2])))
    table.append({"beat": k, "t": round(t, 3), "leftMove": round(move, 3), "leftStepForward": round(step, 3), "yaw": round(yaw)})
    if move > 0.15 and step > 0.1:
        forward.append(k)
    prev = i
# count 1: the residue (mod 8) of the beats with a forward left step that most of them share
res = np.bincount(np.array(forward) % 8, minlength=8) if forward else np.zeros(8, int)
r = int(np.argmax(res))
first = r if phase + r * spc >= 0.5 else r + 8
first_count = phase + first * spc
result = {
    "method": "music onset comb (tempo, beat grid) + leader's forward left step (count 1)",
    "audio": os.path.basename(audio), "take": take, "leader": leader,
    "bpm": round(float(bpm), 2), "secondsPerCount": round(float(spc), 4), "beatPhaseSeconds": round(float(phase), 3),
    "forwardLeftStepBeats": forward, "countOneResidueVotes": res.tolist(),
    "firstCountAt": round(float(first_count), 3),
    "barsInClip": int(((len(J) - 1) / FPS - first_count) // (8 * spc)),
    "beats": table,
}
json.dump(result, open(out, "w"), indent=2)
print(json.dumps({k: v for k, v in result.items() if k != "beats"}, indent=1))
