"""Turn the captured landmarks into smoothed, floor-aligned joint tracks (Blender Z-up, metres) for two dancers."""
import sys, json, numpy as np
src, out = sys.argv[1], sys.argv[2]
d = json.load(open(src)); N = d["frames"]; W, H = d["width"], d["height"]
IDX = dict(nose=0, lEar=7, rEar=8, lSh=11, rSh=12, lEl=13, rEl=14, lWr=15, rWr=16, lHip=23, rHip=24, lKnee=25, rKnee=26,
           lAnk=27, rAnk=28, lHeel=29, rHeel=30, lToe=31, rToe=32)
def fill(a):  # a: [N, ...] with NaN rows -> linear interpolation over time
    t = np.arange(len(a)); flat = a.reshape(len(a), -1); ok = ~np.isnan(flat[:, 0])
    for c in range(flat.shape[1]): flat[:, c] = np.interp(t, t[ok], flat[ok, c])
    return flat.reshape(a.shape)
def smooth(a, k=5):
    ker = np.ones(k) / k; pad = np.pad(a, [(k // 2, k // 2)] + [(0, 0)] * (a.ndim - 1), mode="edge")
    return np.apply_along_axis(lambda v: np.convolve(v, ker, mode="valid"), 0, pad)
persons = []
for p in d["persons"]:
    world = np.full((N, 33, 3), np.nan); img = np.full((N, 33, 2), np.nan)
    for fr in p["frames"]:
        world[fr["f"]] = fr["world"]; img[fr["f"]] = np.array(fr["image"])[:, :2]
    world, img = smooth(fill(world)), smooth(fill(img), 7)
    # MediaPipe world: x right, y down, z towards the camera is negative -> Blender: X = x, Y = -z... keep depth sign: Y = z, Z = -y
    j = np.stack([world[..., 0], world[..., 2], -world[..., 1]], -1)
    # root travel from the image: pixels per metre from the person's pixel height (median), hip centre in the image.
    hip_px = (img[:, 23] + img[:, 24]) / 2 * [W, H]
    top = img[:, [0, 7, 8]].mean(1)[:, 1] * H; foot = img[:, [27, 28]].max(1)[:, 1] * H
    ppm = np.median(foot - top) / 1.6
    root_x = (hip_px[:, 0] - W / 2) / ppm
    ground = np.median(foot); root_y = (foot - ground) / ppm * -2.5   # rough ground-plane depth (lower in frame = closer)
    j = j + np.stack([root_x, root_y, np.zeros(N)], -1)[:, None, :]
    j[..., 2] -= np.percentile(np.minimum(j[:, 27, 2], j[:, 28, 2]), 5)   # floor at z = 0
    joints = {name: j[:, i].round(4).tolist() for name, i in IDX.items()}
    persons.append({"id": p["id"], "detectedFrames": len(p["frames"]), "joints": joints})
# leader = the person on the left of the frame at the start (track 0) in these clips
roles = ["Leader", "Follower"]
for r, p in zip(roles, persons): p["role"] = r
json.dump({"fps": d["fps"], "frames": N, "source": d["source"], "persons": persons}, open(out, "w"))
print("frames", N, [(p["role"], p["detectedFrames"]) for p in persons])
