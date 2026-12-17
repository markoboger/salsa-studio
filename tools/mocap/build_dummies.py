"""Blender (headless): two rigged humanoid dummies driven by captured joint tracks, exported as GLB for Three.js.
Usage: blender -b --factory-startup --python build_dummies.py -- joints.json out.glb"""
import bpy, json, sys
from mathutils import Vector, Matrix
src, out = sys.argv[sys.argv.index("--") + 1:][:2]
d = json.load(open(src)); N = d["frames"]; fps = d["fps"]
bpy.ops.wm.read_factory_settings(use_empty=True)
sc = bpy.context.scene; sc.frame_start, sc.frame_end = 0, N - 1
sc.render.fps = round(fps); sc.render.fps_base = round(fps) / fps

def mid(a, b): return (a + b) / 2
def derived(J, f):
    g = {k: Vector(v[f]) for k, v in J.items()}
    g["pelvis"] = mid(g["lHip"], g["rHip"]); g["neck"] = mid(g["lSh"], g["rSh"])
    g["spine"] = g["pelvis"].lerp(g["neck"], 0.5); g["head"] = mid(g["lEar"], g["rEar"])
    g["headTop"] = g["head"] + (g["head"] - g["neck"]).normalized() * 0.18
    return g
# name: (parent, head joint, tail joint, side reference (a, b) -> vector a - b)
BONES = [
 ("Hips", None, "pelvis", "spine", ("lHip", "rHip")), ("Spine", "Hips", "spine", "neck", ("lSh", "rSh")),
 ("Neck", "Spine", "neck", "head", ("lSh", "rSh")), ("Head", "Neck", "head", "headTop", ("lEar", "rEar")),
 ("LeftArm", "Spine", "lSh", "lEl", ("lSh", "rSh")), ("LeftForeArm", "LeftArm", "lEl", "lWr", ("lSh", "rSh")),
 ("RightArm", "Spine", "rSh", "rEl", ("lSh", "rSh")), ("RightForeArm", "RightArm", "rEl", "rWr", ("lSh", "rSh")),
 ("LeftUpLeg", "Hips", "lHip", "lKnee", ("lHip", "rHip")), ("LeftLeg", "LeftUpLeg", "lKnee", "lAnk", ("lHip", "rHip")),
 ("LeftFoot", "LeftLeg", "lHeel", "lToe", ("lHip", "rHip")),
 ("RightUpLeg", "Hips", "rHip", "rKnee", ("lHip", "rHip")), ("RightLeg", "RightUpLeg", "rKnee", "rAnk", ("lHip", "rHip")),
 ("RightFoot", "RightLeg", "rHeel", "rToe", ("lHip", "rHip")),
]
def frame_matrix(g, head, tail, side):
    y = (g[tail] - g[head]).normalized(); x = (g[side[0]] - g[side[1]]); x = (x - y * x.dot(y)).normalized(); z = x.cross(y)
    m = Matrix((x, y, z)).transposed().to_4x4(); m.translation = g[head]; return m
COLORS = {"Leader": (0.15, 0.3, 0.8, 1), "Follower": (0.1, 0.65, 0.35, 1)}
for p in d["persons"]:
    role, J = p["role"], p["joints"]
    lengths = {}
    for name, _, h, t, _ in BONES:
        ls = sorted((derived(J, f)[t] - derived(J, f)[h]).length for f in range(0, N, 5)); lengths[name] = max(ls[len(ls) // 2], 0.03)
    arm_data = bpy.data.armatures.new(role + "Rig"); arm = bpy.data.objects.new(role, arm_data)
    sc.collection.objects.link(arm); bpy.context.view_layer.objects.active = arm
    bpy.ops.object.mode_set(mode="EDIT")
    g0 = derived(J, 0)
    for name, parent, h, t, side in BONES:   # rest pose: first frame directions, median lengths
        eb = arm_data.edit_bones.new(name); m = frame_matrix(g0, h, t, side)
        eb.head = m.translation; eb.tail = m.translation + m.to_3x3().col[1] * lengths[name]
        eb.align_roll(m.to_3x3().col[2])
        if parent: eb.parent = arm_data.edit_bones[parent]
        eb.use_connect = False
    bpy.ops.object.mode_set(mode="POSE")
    for pb in arm.pose.bones: pb.rotation_mode = "QUATERNION"
    for f in range(N):
        g = derived(J, f)
        for name, _, h, t, side in BONES:
            pb = arm.pose.bones[name]; pb.matrix = frame_matrix(g, h, t, side)
            bpy.context.view_layer.update()
            pb.keyframe_insert("location", frame=f); pb.keyframe_insert("rotation_quaternion", frame=f)
    arm.animation_data.action.name = role + "Capture"
    bpy.ops.object.mode_set(mode="OBJECT")
    sc.frame_set(0)
    mat = bpy.data.materials.new(role + "Material"); mat.diffuse_color = COLORS[role]
    mat.use_nodes = True; mat.node_tree.nodes["Principled BSDF"].inputs["Base Color"].default_value = COLORS[role]
    # dummy geometry: one capsule-ish cylinder per bone, a sphere for the head, parented to the bone
    for name, *_ in BONES:
        bone = arm_data.bones[name]; L = bone.length
        if name == "Head":
            bpy.ops.mesh.primitive_uv_sphere_add(radius=0.11, segments=16, ring_count=8)
        else:
            r = 0.09 if name in ("Hips", "Spine") else 0.045
            bpy.ops.mesh.primitive_cylinder_add(radius=r, depth=L, vertices=12)
            bpy.context.object.data.transform(Matrix.Rotation(-1.5708, 4, "X"))   # cylinder along +Y
        o = bpy.context.object; o.name = role + "_" + name
        o.data.transform(Matrix.Translation((0, L / 2, 0))); o.data.materials.append(mat)
        world = arm.matrix_world @ bone.matrix_local
        o.parent = arm; o.parent_type = "BONE"; o.parent_bone = name
        o.matrix_world = world
bpy.ops.export_scene.gltf(filepath=out, export_format="GLB", export_animations=True, export_animation_mode="ACTIONS",
                          export_force_sampling=True, export_yup=True)
print("EXPORTED", out)
