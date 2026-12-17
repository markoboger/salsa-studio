"""Blender (headless): the real GVHMR capture of both dancers (RGB MoCap, one BVH per person) in one shared world, as GLB.

Each GVHMR person comes in its own gravity-aligned world (Y-up, metres) plus a world_to_camera matrix for the static video
camera (scene_camera.json). Mapping every person through its camera matrix into the first person's world keeps the
partners' real spacing and orientation. The couple is then turned so the video camera looks along
-Z (glTF / Three.js), centred on the floor (y = 0) and exported with one animation per dancer (LeaderCapture, FollowerCapture).

Usage:
  blender -b --factory-startup --python build_gvhmr_capture.py -- PEOPLE_DIR TAKE OUT.glb OUT.meta.json \
      --leader person_0002 --follower person_0001
"""
import bpy, json, math, sys, os
import numpy as np
from mathutils import Matrix, Vector
from bpy_extras.io_utils import axis_conversion

args = sys.argv[sys.argv.index("--") + 1:]
people_dir, take, out_glb, out_meta = args[:4]
opts = dict(zip(args[4::2], args[5::2]))
roles = [("Leader", opts.get("--leader", "person_0002")), ("Follower", opts.get("--follower", "person_0001"))]
VIDEO_FPS = float(opts.get("--fps", "29.97002997002997"))   # GVHMR resamples nothing: frame n is video frame n

FOOT_JOINTS = [7, 8, 10, 11]   # SMPL: ankles, feet
def take_dir(person): return os.path.join(people_dir, person, "takes", take)
def world_to_camera(person):
    return np.array(json.load(open(os.path.join(take_dir(person), "scene_camera.json")))["world_to_camera"], dtype=float)
def joints(person): return np.load(os.path.join(take_dir(person), "corrected_initial_joints.npz"))["joints"].astype(float)
def apply(M, pts): return pts @ M[:3, :3].T + M[:3, 3]

# --- shared world: person i -> camera -> world of the first person, turned so the camera looks along -Z -------------
ref = roles[0][1]
W_ref = world_to_camera(ref)
forward = W_ref[2, :3]                                   # camera +z axis in the reference world
phi = math.atan2(forward[0], forward[2]); theta = math.pi - phi
c, s = math.cos(theta), math.sin(theta)
R_yaw = np.array([[c, 0, s, 0], [0, 1, 0, 0], [-s, 0, c, 0], [0, 0, 0, 1]])
to_shared = {p: R_yaw @ np.linalg.inv(W_ref) @ world_to_camera(p) for _, p in roles}
J = {p: apply(to_shared[p], joints(p)) for _, p in roles}
pelvis = np.concatenate([J[p][:, 0] for _, p in roles])
floor = float(np.percentile(np.concatenate([J[p][:, FOOT_JOINTS, 1].min(1) for _, p in roles]), 5)) - 0.03
centre = np.array([pelvis[:, 0].mean(), floor, pelvis[:, 2].mean()])
T = np.eye(4); T[:3, 3] = -centre
A = {p: T @ to_shared[p] for _, p in roles}
J = {p: apply(A[p], joints(p)) for _, p in roles}
N = min(len(J[p]) for _, p in roles)

bpy.ops.wm.read_factory_settings(use_empty=True)
sc = bpy.context.scene
# glTF export writes key times as frame / (fps * fps_base): this makes them video seconds (frame / 29.97)
sc.render.fps = 30; sc.render.fps_base = VIDEO_FPS / 30
sc.frame_start, sc.frame_end = 1, N   # the BVH importer keys BVH frame n at scene frame n + 1
C = axis_conversion(from_forward="-Z", from_up="Y").to_4x4()   # Y-up (glTF) -> Blender Z-up
COLORS = {"Leader": (0.15, 0.3, 0.8, 1), "Follower": (0.1, 0.65, 0.35, 1)}
# dummy geometry, parented to the bones: (bone, from joint, to joint, radius); joints are bone heads, "name.tail" a bone tail
SEGMENTS = [
    ("Hips", "Hips", "Spine", 0.10), ("Hips", "LeftUpLeg", "RightUpLeg", 0.085),
    ("Spine", "Spine", "Spine1", 0.10), ("Spine1", "Spine1", "Spine2", 0.105), ("Spine2", "Spine2", "Neck", 0.11),
    ("Spine2", "LeftArm", "RightArm", 0.06), ("Neck", "Neck", "Head", 0.045),
    ("LeftArm", "LeftArm", "LeftForeArm", 0.045), ("LeftForeArm", "LeftForeArm", "LeftHand", 0.04),
    ("RightArm", "RightArm", "RightForeArm", 0.045), ("RightForeArm", "RightForeArm", "RightHand", 0.04),
    ("LeftUpLeg", "LeftUpLeg", "LeftLeg", 0.065), ("LeftLeg", "LeftLeg", "LeftFoot", 0.05),
    ("LeftFoot", "LeftFoot", "LeftToeBase", 0.04), ("LeftToeBase", "LeftToeBase", "LeftToeBase.tail", 0.035),
    ("RightUpLeg", "RightUpLeg", "RightLeg", 0.065), ("RightLeg", "RightLeg", "RightFoot", 0.05),
    ("RightFoot", "RightFoot", "RightToeBase", 0.04), ("RightToeBase", "RightToeBase", "RightToeBase.tail", 0.035),
]
SPHERES = [("Head", 0.11, 0.09), ("LeftHand", 0.05, 0.04), ("RightHand", 0.05, 0.04)]   # bone, radius, offset up the bone
def rest_point(arm, ref):
    name, _, end = ref.partition(".")
    b = arm.data.bones[name]
    return arm.matrix_world @ (b.tail_local if end == "tail" else b.head_local)
def attach(arm, o, bone, role, mat):
    o.data.materials.append(mat)
    world = o.matrix_world.copy()
    o.parent = arm; o.parent_type = "BONE"; o.parent_bone = bone
    o.matrix_world = world
meta_dancers, checks = [], []
for role, person in roles:
    bvh = os.path.join(take_dir(person), "motion.bvh")
    bpy.ops.import_anim.bvh(filepath=bvh, target="ARMATURE", global_scale=1.0, frame_start=0, use_fps_scale=False,
                            update_scene_fps=False, update_scene_duration=False, rotate_mode="NATIVE",
                            axis_forward="-Z", axis_up="Y")
    arm = bpy.context.object
    arm.name = role; arm.data.name = role + "Rig"
    arm.animation_data.action.name = role + "Capture"
    G = arm.matrix_world.copy()
    arm.matrix_world = C @ Matrix(A[person].tolist()) @ C.inverted() @ G
    mat = bpy.data.materials.new(role + "Material"); mat.diffuse_color = COLORS[role]
    mat.use_nodes = True; mat.node_tree.nodes["Principled BSDF"].inputs["Base Color"].default_value = COLORS[role]
    arm.data.pose_position = "REST"; bpy.context.view_layer.update()
    for i, (bone, a, b, radius) in enumerate(SEGMENTS):
        p, q = rest_point(arm, a), rest_point(arm, b)
        d = q - p
        bpy.ops.mesh.primitive_cylinder_add(radius=radius, depth=max(d.length, 0.02), vertices=12)
        o = bpy.context.object; o.name = role + "_" + bone + "_" + str(i)
        o.matrix_world = Matrix.Translation((p + q) / 2) @ d.to_track_quat("Z", "Y").to_matrix().to_4x4()
        attach(arm, o, bone, role, mat)
    for bone, radius, up in SPHERES:
        b = arm.data.bones[bone]
        centre = arm.matrix_world @ (b.head_local + (b.tail_local - b.head_local).normalized() * up)
        bpy.ops.mesh.primitive_uv_sphere_add(radius=radius, segments=16, ring_count=8, location=centre)
        o = bpy.context.object; o.name = role + "_" + bone
        attach(arm, o, bone, role, mat)
    arm.data.pose_position = "POSE"
    # check: the imported, re-placed rig must reproduce the shared-world GVHMR pelvis track
    errs = []
    for f in range(0, N, 17):
        sc.frame_set(f + 1)
        got = arm.matrix_world @ arm.pose.bones["Hips"].head
        want = C @ Vector(J[person][f, 0].tolist())
        errs.append((got - want).length)
    checks.append((role, max(errs)))
    p0 = J[person][0]
    meta_dancers.append({
        "role": role, "person": person, "animation": role + "Capture", "bvh": bvh,
        "bones": len(arm.data.bones), "boneNames": [b.name for b in arm.data.bones],
        "pelvisStart": [round(v, 4) for v in p0[0].tolist()],
        "pelvisEnd": [round(v, 4) for v in J[person][N - 1, 0].tolist()],
        "headHeightMedian": round(float(np.median(J[person][:, 15, 1])), 3),
        "maxPelvisCheckErrorMetres": round(max(errs), 5),
    })
sc.frame_set(1)
lead, follow = J[roles[0][1]], J[roles[1][1]]
def facing(Jp):   # direction the dancer faces in the floor plane (SMPL joint 1 = left hip, 2 = right hip)
    side = Jp[:, 1] - Jp[:, 2]; f = np.cross(side, [0, 1, 0]); f[:, 1] = 0
    return f / np.linalg.norm(f, axis=1, keepdims=True)
gap = np.linalg.norm((lead[:, 0] - follow[:, 0])[:, [0, 2]], axis=1)
toward = (follow[:, 0] - lead[:, 0]); toward[:, 1] = 0; toward /= np.linalg.norm(toward, axis=1, keepdims=True)
bpy.ops.export_scene.gltf(filepath=out_glb, export_format="GLB", export_animations=True, export_animation_mode="ACTIONS",
                          export_force_sampling=True, export_yup=True, export_frame_range=True,
                          export_anim_slide_to_zero=True)
meta = {
    "name": "GVHMR: Library of Dance Salsa - Basic (Nick and Melissa Enge)", "asset": os.path.basename(out_glb),
    "source": "RGB MoCap GVHMR (SMPL-X), " + people_dir, "take": take,
    "frames": int(N), "fps": VIDEO_FPS, "durationSeconds": round((N - 1) / VIDEO_FPS, 4),
    "coordinateSystem": "glTF: Y up, metres, video camera looks along -Z, floor at y = 0, couple centred at x = z = 0",
    "floorShiftMetres": round(floor, 4),
    "dancers": meta_dancers,
    "partnerDistanceMetres": {"start": round(float(gap[0]), 3), "median": round(float(np.median(gap)), 3),
                              "min": round(float(gap.min()), 3), "max": round(float(gap.max()), 3)},
    "facingEachOtherMedianCos": {"leader": round(float(np.median((facing(lead) * toward).sum(1))), 3),
                                 "follower": round(float(np.median((facing(follow) * -toward).sum(1))), 3)},
}
json.dump(meta, open(out_meta, "w"), indent=2)
print("CHECKS", checks)
print("EXPORTED", out_glb, os.path.getsize(out_glb))
