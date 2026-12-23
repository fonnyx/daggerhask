"""Builds the skeleton warrior in Blender: its bones, rig and animation.

    blender --background --python art/skeleton.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). One frame of the timeline is one sprite, and markers
show where each motion starts. Units are metres; the skeleton faces -Y, towards
the camera, so +X is on the viewer's right.
"""
import math
import os
import sys

import bpy
import numpy as np
from mathutils import Euler, Matrix, Quaternion, Vector

HERE = os.path.dirname(os.path.abspath(__file__))
SCENE = "Skeleton warrior"

# Motions in the order of the sheet's rows, with how many frames each has. The
# game's 'Motion' must agree.
MOTIONS = [("Stand", 4), ("Walk", 8), ("Raise", 5), ("Swing", 6), ("Stagger", 5), ("Fall", 8)]


def V(*a):
    return Vector(a)


def sided(p, s):
    """A point given for the viewer's right, on side s (1 or -1)."""
    return V(p[0] * s, p[1], p[2])


# Shapes ----------------------------------------------------------------------
# Each is a list of vertices and one of faces, joined up into meshes later.

def loft(points, radii, segments=12, up=V(0, 1, 0)):
    """A tube along points; each radius is a number, or (across, along up)."""
    verts, faces, n = [], [], len(points)
    for i, p in enumerate(points):
        along = (points[min(n - 1, i + 1)] - points[max(0, i - 1)]).normalized()
        side = along.cross(up)
        side = (side if side.length > 1e-3 else along.cross(V(1, 0, 0))).normalized()
        other = side.cross(along)
        a, b = radii[i] if isinstance(radii[i], tuple) else (radii[i], radii[i])
        for k in range(segments):
            t = 2 * math.pi * k / segments
            verts.append(p + side * (a * math.cos(t)) + other * (b * math.sin(t)))
    for i in range(n - 1):
        for k in range(segments):
            q = (k + 1) % segments
            faces.append((i * segments + k, i * segments + q, (i + 1) * segments + q, (i + 1) * segments + k))
    faces.append(tuple(reversed(range(segments))))
    faces.append(tuple((n - 1) * segments + k for k in range(segments)))
    return verts, faces


def ellipsoid(centre, radii, turn=(0, 0, 0), rings=12, segments=18):
    rot = Euler(turn).to_matrix()
    verts, faces = [centre + rot @ V(0, 0, radii[2])], []
    for i in range(1, rings):
        a = math.pi * i / rings
        for k in range(segments):
            b = 2 * math.pi * k / segments
            verts.append(centre + rot @ V(radii[0] * math.sin(a) * math.cos(b), radii[1] * math.sin(a) * math.sin(b), radii[2] * math.cos(a)))
    verts.append(centre - rot @ V(0, 0, radii[2]))
    at = lambda i, k: 1 + (i - 1) * segments + k % segments
    for k in range(segments):
        faces.append((0, at(1, k), at(1, k + 1)))
        faces.append((len(verts) - 1, at(rings - 1, k + 1), at(rings - 1, k)))
        for i in range(1, rings - 1):
            faces.append((at(i, k), at(i + 1, k), at(i + 1, k + 1), at(i, k + 1)))
    return verts, faces


def box(centre, half, turn=(0, 0, 0)):
    rot = Euler(turn).to_matrix()
    verts = [centre + rot @ V(x * half[0], y * half[1], z * half[2]) for x in (-1, 1) for y in (-1, 1) for z in (-1, 1)]
    return verts, [(0, 1, 3, 2), (4, 6, 7, 5), (0, 4, 5, 1), (2, 3, 7, 6), (0, 2, 6, 4), (1, 5, 7, 3)]


def shaft(a, b, mid, top, bottom, bow=V(0, 0, 0)):
    """A long bone: slender in the middle, with knobbly ends."""
    profile = [(0, top * .55), (.025, top * .9), (.06, top), (.11, top * .85), (.2, mid * 1.15), (.35, mid), (.5, mid * .95),
               (.65, mid), (.8, mid * 1.15), (.89, bottom * .85), (.94, bottom), (.975, bottom * .9), (1, bottom * .55)]
    return loft([a.lerp(b, t) + bow * math.sin(math.pi * t) for t, _ in profile], [r for _, r in profile])


def curve(points, steps=8):
    """Catmull-Rom through some points."""
    ps = [points[0] * 2 - points[1]] + points + [points[-1] * 2 - points[-2]]
    out = []
    for i in range(1, len(ps) - 2):
        a, b, c, d = ps[i - 1:i + 3]
        for k in range(steps):
            t = k / steps
            out.append(((b * 2) + (c - a) * t + (a * 2 - b * 5 + c * 4 - d) * t * t + (b * 3 - a - c * 3 + d) * t ** 3) * .5)
    return out + [points[-1]]


class Builder:
    def __init__(self, scene):
        self.scene = scene
        self.materials = make_materials()

    def mesh(self, name, shapes, material, fuse=0.0, cut=()):
        """One object from many shapes. fuse melts them into a single skin with
        voxels of that size, and cut gives ellipsoids to hollow out of it."""
        verts, faces = [], []
        for vs, fs in shapes:
            faces += [tuple(len(verts) + i for i in f) for f in fs]
            verts += vs
        me = bpy.data.meshes.new(name)
        me.from_pydata(verts, [], faces)
        ob = bpy.data.objects.new(name, me)
        self.scene.collection.objects.link(ob)
        extra = []
        if fuse:
            m = ob.modifiers.new("Fuse", 'REMESH')
            m.mode, m.voxel_size = 'VOXEL', fuse
            m = ob.modifiers.new("Soften", 'SMOOTH')
            m.factor, m.iterations = .5, 4
        for i, hole in enumerate(cut):
            cutter = self.mesh(f"{name} cutter {i}", [ellipsoid(*hole)], material)
            extra.append(cutter)
            m = ob.modifiers.new("Cut", 'BOOLEAN')
            m.operation, m.object, m.solver = 'DIFFERENCE', cutter, 'EXACT'
        if ob.modifiers:
            bpy.context.view_layer.update()
            done = bpy.data.meshes.new_from_object(ob.evaluated_get(bpy.context.evaluated_depsgraph_get()))
            ob.modifiers.clear()
            ob.data = done
            bpy.data.meshes.remove(me)
            done.name, me = name, done
        for o in extra:
            gone = o.data
            bpy.data.objects.remove(o)
            bpy.data.meshes.remove(gone)
        me.materials.clear()
        me.materials.append(self.materials[material])
        if cut:
            me.materials.append(self.materials["Hollow"])
            for f in me.polygons:
                for centre, radii, *turn in cut:
                    q = Euler(turn[0] if turn else (0, 0, 0)).to_matrix().transposed() @ (f.center - centre)
                    if sum((q[i] / radii[i]) ** 2 for i in range(3)) < 1.06:
                        f.material_index = 1
        me.polygons.foreach_set("use_smooth", [material != "Steel"] * len(me.polygons))
        # Where each vertex was at rest, for textures to hold on to.
        rest = me.attributes.new("rest", 'FLOAT_VECTOR', 'POINT')
        rest.data.foreach_set("vector", np.array([v.co for v in me.vertices], dtype=np.float32).ravel())
        return ob


def make_materials():
    def make(name, dark, light, grime, rough, metal=0.0, scale=14.0):
        old = bpy.data.materials.get(name)
        if old:
            bpy.data.materials.remove(old)
        m = bpy.data.materials.new(name)
        m.use_nodes = True
        nt = m.node_tree
        n, link = nt.nodes, nt.links.new
        n.clear()
        out, bsdf = n.new('ShaderNodeOutputMaterial'), n.new('ShaderNodeBsdfPrincipled')
        rest, noise, ramp = n.new('ShaderNodeAttribute'), n.new('ShaderNodeTexNoise'), n.new('ShaderNodeValToRGB')
        rest.attribute_name = "rest"
        noise.inputs['Scale'].default_value = scale
        noise.inputs['Detail'].default_value = 3
        ramp.color_ramp.elements[0].position, ramp.color_ramp.elements[1].position = .36, .62
        ramp.color_ramp.elements[0].color, ramp.color_ramp.elements[1].color = (*dark, 1), (*light, 1)
        # Dirt gathers where little light gets in.
        ao, mix = n.new('ShaderNodeAmbientOcclusion'), n.new('ShaderNodeMix')
        ao.inputs['Distance'].default_value = .05
        mix.data_type = 'RGBA'
        colours = [s for s in mix.inputs if s.type == 'RGBA']
        colours[0].default_value = (*grime, 1)
        link(rest.outputs['Vector'], noise.inputs['Vector'])
        link(noise.outputs[0], ramp.inputs[0])
        link(ramp.outputs[0], colours[1])
        link(ao.outputs['AO'], mix.inputs[0])
        link([s for s in mix.outputs if s.type == 'RGBA'][0], bsdf.inputs['Base Color'])
        bsdf.inputs['Roughness'].default_value = rough
        bsdf.inputs['Metallic'].default_value = metal
        link(bsdf.outputs[0], out.inputs[0])
        m.diffuse_color = (*light, 1)
        return m
    return {
        "Bone": make("Bone", (.36, .29, .18), (.66, .58, .42), (.07, .045, .025), .7),
        "Teeth": make("Teeth", (.6, .52, .36), (.8, .74, .58), (.12, .08, .04), .5),
        "Hollow": make("Hollow", (.012, .009, .007), (.02, .015, .011), (.004, .003, .003), 1),
        "Leather": make("Leather", (.06, .028, .014), (.15, .075, .036), (.015, .008, .005), .75),
        "Steel": make("Steel", (.30, .29, .28), (.56, .56, .57), (.12, .09, .07), .42, .55, 22),
        "Brass": make("Brass", (.13, .075, .03), (.30, .19, .08), (.03, .018, .01), .5, .4),
    }


# The skeleton at rest --------------------------------------------------------

HIP, KNEE, ANKLE = V(.092, 0, .93), V(.105, -.022, .51), V(.11, .02, .10)
SHOULDER, ELBOW, WRIST = V(.195, .015, 1.435), V(.235, .045, 1.145), V(.25, -.01, .885)
NAPE = V(0, .01, 1.575)
FIST = WRIST + V(0, -.012, -.075)       # where a grip passes through the hand

SIDES = [("L", 1), ("R", -1)]           # as the skeleton has them, so L holds the sword


def bones():
    """Name, parent, head and tail of every bone of the rig."""
    out = [("pelvis", None, V(0, 0, .95), V(0, 0, 1.05)), ("spine", "pelvis", V(0, .025, 1.05), V(0, .03, 1.2)),
           ("chest", "spine", V(0, .03, 1.2), V(0, .03, 1.49)), ("neck", "chest", V(0, .03, 1.49), NAPE),
           ("head", "neck", NAPE, V(0, .01, 1.84)), ("jaw", "head", V(0, .0, 1.642), V(0, -.11, 1.56))]
    for n, s in SIDES:
        out += [("upperarm." + n, "chest", sided(SHOULDER, s), sided(ELBOW, s)), ("forearm." + n, "upperarm." + n, sided(ELBOW, s), sided(WRIST, s)),
                ("hand." + n, "forearm." + n, sided(WRIST, s), sided(FIST, s)),
                ("thigh." + n, "pelvis", sided(HIP, s), sided(KNEE, s)), ("shin." + n, "thigh." + n, sided(KNEE, s), sided(ANKLE, s)),
                ("foot." + n, "shin." + n, sided(ANKLE, s), sided(V(.12, -.14, .03), s))]
    return out + [("sword", "hand.L", FIST, FIST + V(0, -.2, 0))]


def build_parts(b):
    """Every mesh, with the bone that carries it."""
    parts = []
    def part(bone, name, shapes, material="Bone", **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))

    # Skull. Big for a man's, as it has to read from across a room.
    c = V(0, 0, 0)
    skull = [ellipsoid(V(0, .022, 1.728), (.093, .112, .092)), ellipsoid(V(0, -.03, 1.728), (.08, .078, .072)), ellipsoid(V(0, -.05, 1.655), (.058, .05, .058)),
             ellipsoid(V(0, -.066, 1.612), (.043, .042, .026))]
    for _, s in SIDES:
        skull += [ellipsoid(sided(V(.039, -.092, 1.714), s), (.038, .022, .013), (0, s * -.34, 0)),
                  ellipsoid(sided(V(.062, -.066, 1.648), s), (.024, .028, .016), (0, s * .3, 0)),
                  loft([sided(p, s) for p in curve([V(.068, -.06, 1.65), V(.086, -.01, 1.655), V(.084, .04, 1.665)], 5)], [.009] * 11),
                  loft([sided(V(.034, -.075, 1.69), s), sided(V(.024, -.098, 1.63), s)], [.01, .012])]
    skull += [loft([V(0, -.1, 1.7), V(0, -.112, 1.672)], [.012, .009])]
    holes = [(sided(V(.0385, -.105, 1.681), s), (.030, .058, .0265), (0, s * -.3, 0)) for _, s in SIDES]
    holes += [(sided(V(.0075, -.115, 1.638), s), (.0095, .045, .02), (0, s * -.25, 0)) for _, s in SIDES]
    part("head", "Skull", skull, fuse=.0045, cut=holes)
    arc = lambda x, y0, r: y0 + r - math.sqrt(max(0, r * r - x * x))
    part("head", "Upper teeth", [box(V(x, arc(x, -.108, .05), 1.587), (.0044, .005, .0105)) for x in [(i - 3.5) * .0104 for i in range(8)]], "Teeth")
    jaw = []
    for _, s in SIDES:
        jaw.append(loft([sided(p, s) for p in curve([V(.074, .0, 1.645), V(.07, -.005, 1.59), V(.052, -.055, 1.553), V(.018, -.1, 1.54), V(-.004, -.104, 1.54)], 5)],
                        [(.007, .013)] * 5 + [(.011, .013)] * 16, up=V(0, 0, 1)))
    part("jaw", "Jaw", jaw + [ellipsoid(V(0, -.1, 1.538), (.024, .014, .015))], fuse=.0045)
    part("jaw", "Lower teeth", [box(V(x, arc(x, -.103, .045), 1.563), (.0044, .005, .009)) for x in [(i - 3) * .0104 for i in range(7)]], "Teeth")

    for bone, ob in parts:
        for v in ob.data.vertices:
            v.co = NAPE + (v.co - NAPE) * 1.12

    # Backbone, thick enough to show between the ribs.
    def vertebra(z, y, r):
        return [ellipsoid(V(0, y, z), (r, r * .85, .0135)), ellipsoid(V(0, y + r * 1.4, z - .008), (.007, .022, .008)), box(V(0, y + r * .7, z), (r * 1.55, .007, .006))]
    def backbone(z0, z1, n, y, r):
        return [s for i in range(n) for s in vertebra(z0 + (z1 - z0) * i / (n - 1), y(i / (n - 1)), r)]
    part("spine", "Lumbar spine", backbone(1.045, 1.195, 5, lambda t: .03 - .012 * math.sin(math.pi * t), .031) + [loft([V(0, .03, 1.03), V(0, .03, 1.2)], [.018, .018])])
    part("neck", "Neck", backbone(1.495, 1.59, 4, lambda t: .03 - .015 * t, .023) + [loft([V(0, .03, 1.48), V(0, .012, 1.61)], [.014, .014])])

    ribs = backbone(1.222, 1.47, 8, lambda t: .035 + .028 * math.sin(math.pi * t), .026) + [loft([V(0, .035, 1.2), V(0, .06, 1.34), V(0, .035, 1.49)], [.016] * 3)]
    for k, (wide, deep, z, end) in enumerate([(.098, .085, 1.462, 172), (.132, .104, 1.428, 172), (.151, .118, 1.391, 171), (.160, .126, 1.353, 170), (.163, .128, 1.314, 168), (.157, .122, 1.275, 140), (.142, .11, 1.238, 112)]):
        for _, s in SIDES:
            pts = []
            for i in range(19):
                a = math.radians(6 + (end - 6) * i / 18)
                # Down towards the side, then up again to the breastbone.
                pts.append(V(s * wide * math.sin(a) ** .85, -.022 + deep * math.cos(a), z - .045 * math.sin(a * .62) ** 2 + (.026 * max(0, (a - 2.3) / .7) if k > 2 else 0)))
            ribs.append(loft(pts, [(.0075, .0125)] * 17 + [(.0075, .011), (.006, .009)], 8, up=V(0, 0, 1)))
    ribs += [loft([V(0, -.108, 1.452), V(0, -.122, 1.425), V(0, -.136, 1.37), V(0, -.142, 1.31), V(0, -.136, 1.268)], [(.026, .009), (.021, .01), (.017, .01), (.017, .009), (.007, .006)])]
    for _, s in SIDES:
        ribs.append(loft([sided(p, s) for p in curve([V(.014, -.112, 1.452), V(.075, -.108, 1.468), V(.135, -.045, 1.472), V(.196, .006, 1.458)], 5)], [.0125] * 16))
        # Shoulder blade, and the crest that ends over the shoulder.
        ribs += [loft([sided(V(.09, .108, 1.45), s), sided(V(.105, .118, 1.38), s), sided(V(.085, .11, 1.29), s)], [(.03, .008), (.042, .009), (.01, .006)]),
                 loft([sided(V(.07, .115, 1.42), s), sided(V(.14, .09, 1.455), s), sided(V(.205, .022, 1.458), s)], [.009, .013, .02])]
    part("chest", "Ribcage", ribs)

    hips = [ellipsoid(V(0, .055, .99), (.043, .026, .06)), ellipsoid(V(0, .06, .925), (.018, .014, .035))]
    for _, s in SIDES:
        hips += [ellipsoid(sided(V(.088, .018, 1.012), s), (.075, .017, .066), (.25, s * -.32, s * .75)),
                 loft([sided(p, s) for p in curve([V(.035, .07, 1.045), V(.1, .045, 1.078), V(.142, -.03, 1.045), V(.138, -.058, 1.005)], 5)], [.0135] * 16),
                 ellipsoid(sided(HIP, s) + V(0, .005, .008), (.034, .034, .034)),
                 loft([sided(V(.085, -.005, .925), s), sided(V(.045, -.042, .912), s), V(0, -.052, .9)], [.016, .013, .016]),
                 loft([sided(p, s) for p in curve([V(.09, .02, .92), V(.07, .02, .855), V(.04, -.01, .848), V(.008, -.045, .888)], 4)], [.015] * 13)]
    part("pelvis", "Pelvis", hips, fuse=.0055)

    for n, s in SIDES:
        S, E, W, H, K, A = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST, HIP, KNEE, ANKLE)]
        part("upperarm." + n, "Humerus." + n, [shaft(S, E, .0165, .029, .0265), ellipsoid(E + V(.014, 0, .004), (.017, .021, .02)), ellipsoid(E + V(-.014, 0, .004), (.017, .021, .02))])
        o = V(s * .0145, 0, 0)
        part("forearm." + n, "Forearm." + n, [shaft(E + V(0, .008, .008) - o, W - o * .9, .0095, .021, .013, -o * .5), shaft(E - o * -.8, W + o * .9, .0105, .017, .018, o * .7)])
        part("thigh." + n, "Femur." + n, [ellipsoid(H, (.029, .029, .029)), loft([H, H + V(s * .034, .004, -.03)], [.018, .02]), shaft(H + V(s * .032, .004, -.012), K, .0195, .028, .032, V(s * .006, -.012, 0)),
                                       ellipsoid(K + V(.019, .004, .006), (.021, .029, .024)), ellipsoid(K + V(-.019, .004, .006), (.021, .029, .024))])
        part("shin." + n, "Shin." + n, [shaft(K + V(0, .004, -.026), A, .0165, .034, .024, V(0, -.004, 0)), shaft(K + V(s * .031, .016, -.045), A + V(s * .026, .008, -.01), .0075, .013, .013), ellipsoid(K + V(0, -.032, -.012), (.02, .016, .026))])
        # Boots, too big for what is left in them. Their legs go with the shin.
        toe, up = V(s * .012, 0, 0), (K - A).normalized()
        part("foot." + n, "Boot." + n, [ellipsoid(A + V(0, .012, -.055), (.044, .054, .045)), ellipsoid(A, (.043, .046, .045)), ellipsoid(A + toe + V(0, -.07, -.066), (.045, .075, .034)),
                                      ellipsoid(A + toe * 1.6 + V(0, -.135, -.072), (.047, .05, .028)), box(A + toe * .8 + V(0, -.06, -.093), (.043, .1, .007))], "Leather", fuse=.0055)
        part("shin." + n, "Boot leg." + n, [loft([A + up * d for d in (-.02, .03, .085, .118)], [.041, .042, .05, .056]), loft([A + up * .1, A + up * .124], [.062, .062])], "Leather", fuse=.0055)
        part("hand." + n, "Hand." + n, hand(W, s, grip=n == "L"))

    # The sword, made along its bone: -Y is up the blade, and X is across it.
    blade, faces, ys = [], [], [(.055, .026), (.4, .0245), (.68, .021), (.77, .013), (.81, .0005)]
    rows = 34
    for i in range(rows + 1):
        d = ys[0][0] + (ys[-1][0] - ys[0][0]) * i / rows
        w = np.interp(d, [y for y, _ in ys], [w for _, w in ys])
        nicks = [w * (.8 if i in (9, 21, 22) else 1), w * (.82 if i in (14, 27) else 1)]
        for x, z in [(-nicks[0], 0), (-.004, .0055), (.004, .0055), (nicks[1], 0), (.004, -.0055), (-.004, -.0055)]:
            blade.append(FIST + V(x if w > .004 else x * w / .004, -d, z * min(1, w / .012)))
    for i in range(rows):
        faces += [(i * 6 + k, i * 6 + (k + 1) % 6, i * 6 + 6 + (k + 1) % 6, i * 6 + 6 + k) for k in range(6)]
    part("sword", "Blade", [(blade, faces + [(5, 4, 3, 2, 1, 0)])], "Steel")
    part("sword", "Hilt", [loft([FIST + V(x, -.05 - .008 * abs(x / .1) ** 2, 0) for x in (-.1, -.09, -.04, 0, .04, .09, .1)], [.007, .012, .0095, .012, .0095, .012, .007], up=V(0, 0, 1)),
                           ellipsoid(FIST + V(0, .078, 0), (.019, .017, .019))], "Brass")
    part("sword", "Grip", [loft([FIST + V(0, .07 - .115 * i / 10, 0) for i in range(11)], [.0125 if i % 2 else .0145 for i in range(11)], up=V(0, 0, 1))], "Leather")
    return parts


def hand(w, s, grip):
    """Bones of a hand below the wrist w: a fist round the sword's grip, whose
    axis is Y, or else half open."""
    shapes = [ellipsoid(w + V(0, -.004, -.01), (.023, .015, .014))]
    f = w + V(0, -.012, -.075)
    for i in range(4):
        y = -.03 + .02 * i
        if grip:
            # The back of the hand is outside, and the fingers come round below.
            path = [w + V(s * .008, y * .5, -.015), f + V(s * .026, y, .022), f + V(s * .029, y, -.012), f + V(s * .006, y, -.03), f + V(-s * .02, y, -.02), f + V(-s * .02, y, .002)]
        else:
            long = [.9, 1.05, 1, .8][i]
            path = [w + V(0, y * .5, -.015), w + V(s * .004, y, -.07), w + V(s * .002, y * 1.35, -.07 - .042 * long), w + V(-s * .012, y * 1.5, -.07 - .072 * long), w + V(-s * .03, y * 1.5, -.07 - .088 * long)]
        r = .0082 if grip else .0075
        shapes.append(loft(path, [r] * len(path), 8, up=V(.3, 1, .2)))
        shapes += [ellipsoid(p, (r * 1.35,) * 3, rings=6, segments=8) for p in path[1:-1]]
    thumb = [w + V(0, -.012, -.018), f + V(-s * .012, -.045, .03), f + V(-s * .026, -.04, .006), f + V(-s * .024, -.03, -.016)] if grip else [w + V(0, -.012, -.018), w + V(-s * .012, -.04, -.045), w + V(-s * .018, -.052, -.078), w + V(-s * .02, -.05, -.1)]
    return shapes + [loft(thumb, [.0085, .0085, .008, .006], 8, up=V(.3, 1, .2))]


# Rig -------------------------------------------------------------------------

def build_rig(scene, parts):
    arm = bpy.data.armatures.new("Skeleton rig")
    rig = bpy.data.objects.new("Skeleton rig", arm)
    scene.collection.objects.link(rig)
    bpy.context.view_layer.objects.active = rig
    bpy.ops.object.mode_set(mode='EDIT')
    for name, parent, head, tail in bones():
        e = arm.edit_bones.new(name)
        e.head, e.tail = head, tail
        if parent:
            e.parent = arm.edit_bones[parent]
    bpy.ops.object.mode_set(mode='OBJECT')
    rig.show_in_front, arm.display_type = True, 'STICK'
    for bone, ob in parts:
        # Bones are stiff, so every vertex follows just one.
        ob.vertex_groups.new(name=bone).add(range(len(ob.data.vertices)), 1, 'REPLACE')
        ob.modifiers.new("Rig", 'ARMATURE').object = rig
        ob.parent = rig
    for p in rig.pose.bones:
        p.rotation_mode = 'QUATERNION'
    return rig


def frame_of(along, hinge):
    """Axes with Y along a limb and X near its hinge."""
    y = along.normalized()
    x = (hinge - y * hinge.dot(y)).normalized()
    return Matrix((x, y, x.cross(y))).transposed()


def two_bones(a, target, first, second, towards):
    """Where the joint of a limb goes for its end to reach a target, bending
    towards some way, with the end pulled in if that is too far."""
    d = target - a
    reach = min(d.length, (first + second) * .998)
    u = d.normalized()
    along = (first ** 2 - second ** 2 + reach ** 2) / (2 * reach)
    out = (towards - u * towards.dot(u)).normalized()
    return a + u * along + out * math.sqrt(max(0, first ** 2 - along ** 2)), a + u * reach


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}


class Pose:
    """Where the body, hands and feet are; the limbs are worked out from that.
    Angles are degrees (nod forward, lean to the viewer's right, turn), hands and
    ankles are places, blade is the way that the sword points, and flat turns the flat of it
    to face some way (0 leaves it to the forearm)."""

    def __init__(self, **kw):
        self.at = dict(
            hips=V(0, 0, -.035), hips_turn=V(0, 0, 0), spine=V(4, 0, 0), chest=V(6, 0, 0), neck=V(2, 0, 0), head=V(-4, 0, 0), jaw=V(4, 0, 0),
            hand_l=V(.36, -.2, 1.03), hand_r=V(-.31, -.13, .93), blade=V(.2, -.22, .95), flat=V(0, 0, 0), elbow_l=V(.75, .8, -.2), elbow_r=V(-.7, .8, -.1),
            foot_l=V(.15, .07, .1), foot_r=V(-.14, -.08, .1), toe_l=V(0, 0, 14), toe_r=V(0, 0, -10), knee_l=V(.16, -1, 0), knee_r=V(-.14, -1, 0))
        self.at.update({k: V(*v) for k, v in kw.items()})

    def but(self, **kw):
        p = Pose()
        p.at = {**self.at, **{k: V(*v) for k, v in kw.items()}}
        return p

    def to(self, other, t):
        p = Pose()
        p.at = {k: a.lerp(other.at[k], t) for k, a in self.at.items()}
        return p

    def matrices(self):
        """Every bone's place, as a matrix that moves it there from rest."""
        g, m = self.at, {}
        turn = lambda a: Euler([math.radians(-a[0]) * -1, math.radians(a[1]), math.radians(a[2])], 'XYZ').to_matrix().to_4x4()
        about = lambda p, r: Matrix.Translation(p) @ r @ Matrix.Translation(-p)
        m["pelvis"] = Matrix.Translation(g["hips"]) @ about(REST["pelvis"][1], turn(g["hips_turn"]))
        for b, parent in [("spine", "pelvis"), ("chest", "spine"), ("neck", "chest"), ("head", "neck"), ("jaw", "head")]:
            m[b] = m[parent] @ about(REST[b][1], turn(g[b]))

        def limb(upper, lower, target, towards):
            a0, b0, c0 = REST[upper][1], REST[lower][1], REST[lower][2]
            a = m[REST[upper][0]] @ a0
            b, c = two_bones(a, target, (b0 - a0).length, (c0 - b0).length, towards)
            hinge0, hinge = (b0 - a0).cross(c0 - a0), (b - a).cross(c - a)
            for name, p0, q0, p, q in [(upper, a0, b0, a, b), (lower, b0, c0, b, c)]:
                rot = frame_of(q - p, hinge) @ frame_of(q0 - p0, hinge0).transposed()
                m[name] = Matrix.Translation(p) @ rot.to_4x4() @ Matrix.Translation(-p0)
            return b, c

        for n, s in SIDES:
            k = n.lower()
            e, w = limb("upperarm." + n, "forearm." + n, g["hand_" + k], g["elbow_" + k])
            w0 = REST["hand." + n][1]
            if n == "L":
                # The blade says how the hand is turned, and the forearm the rest.
                y, y0 = g["blade"].normalized(), V(0, -1, 0)
                rot = frame_of(y, (w - e).normalized() + g["flat"]) @ frame_of(y0, V(0, 0, -1)).transposed()
            else:
                rot = m["forearm." + n].to_3x3()
            m["hand." + n] = Matrix.Translation(w) @ rot.to_4x4() @ Matrix.Translation(-w0)
            _, a = limb("thigh." + n, "shin." + n, g["foot_" + k], g["knee_" + k])
            m["foot." + n] = Matrix.Translation(a) @ turn(g["toe_" + k]) @ Matrix.Translation(-REST["foot." + n][1])
        m["sword"] = m["hand.L"]
        return m


def key_pose(rig, moves, frame):
    """Turn matrices that move bones from rest into keys on their channels."""
    for name, (parent, _, _) in REST.items():
        rest = rig.data.bones[name].matrix_local
        # Rest and posed places of the bone, both as its parent sees them.
        if parent:
            up = rig.data.bones[parent].matrix_local
            basis = (up.inverted() @ rest).inverted() @ (moves[parent] @ up).inverted() @ (moves[name] @ rest)
        else:
            basis = rest.inverted() @ moves[name] @ rest
        p = rig.pose.bones[name]
        loc, rot, _ = basis.decompose()
        if p.rotation_quaternion.dot(rot) < 0:
            rot.negate()
        p.location, p.rotation_quaternion = loc, rot
        p.keyframe_insert("location", frame=frame)
        p.keyframe_insert("rotation_quaternion", frame=frame)


# Motion ----------------------------------------------------------------------

READY = Pose()


def stand():
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); b = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.006 * b, 0, -.035 + .006 * a), chest=(6 - 1.5 * a, .8 * b, 0), head=(-4 + 2 * a, -2 * b, 3 * b), hand_l=(.36 + .004 * b, -.2, 1.03 + .012 * a), hand_r=(-.31, -.13, .93 + .01 * a),
                        blade=(.2 + .03 * b, -.22, .95))


def walk():
    for i in range(8):
        a = 2 * math.pi * i / 8
        def foot(phase, x):
            # On the ground for half the time, going back, then swung forward.
            y, lift = -.27 * math.cos(phase), max(0, -math.sin(phase))
            return (x, y - .02, .1 + .13 * lift), (22 * lift * math.cos(phase) - 16 * max(0, math.cos(phase)) ** 3 + 24 * max(0, -math.cos(phase)) ** 3, 0, 9 if x > 0 else -9)
        (fl, tl), (fr, tr) = foot(a, .1), foot(a + math.pi, -.1)
        fl = (fl[0], fl[1], fl[2] + .04 * max(0, tl[0] / 24)); fr = (fr[0], fr[1], fr[2] + .04 * max(0, tr[0] / 24))
        c, s2 = math.cos(a), math.cos(2 * a)
        yield READY.but(hips=(.018 * math.sin(a), -.02, -.05 - .018 * s2), hips_turn=(4, 2.5 * math.sin(a), 7 * c), spine=(6, 0, -4 * c), chest=(8, -2.5 * math.sin(a), -9 * c), head=(-10, 1.5 * math.sin(a), 6 * c),
                        jaw=(5 + 4 * abs(s2), 0, 0), foot_l=fl, foot_r=fr, toe_l=tl, toe_r=tr,
                        hand_l=(.36, -.2 + .05 * c, 1.04 - .015 * s2), hand_r=(-.29, -.06 - .2 * c, .95 + .04 * abs(c)), blade=(.24 + .05 * math.sin(a), -.3 + .08 * c, .9))


LIFTED = READY.but(hips=(.03, .05, -.05), hips_turn=(-2, 0, 10), spine=(-4, 2, 8), chest=(-8, 4, 14), neck=(4, 0, -8), head=(8, -3, -14), jaw=(20, 0, 0),
                   hand_l=(.37, .06, 1.68), blade=(-.22, .42, .88), elbow_l=(1, .25, -.2), hand_r=(-.36, -.3, 1.12), elbow_r=(-1, .4, -.3), foot_l=(.17, .16, .1), foot_r=(-.13, -.12, .1))


def raise_sword():
    out = READY.but(hand_l=(.45, -.14, 1.36), blade=(.5, .1, .85), chest=(0, 2, 6), jaw=(10, 0, 0), elbow_l=(1, .5, -.4))
    yield READY.to(out, .55)
    yield out.to(LIFTED, .35)
    yield out.to(LIFTED, .85)
    yield LIFTED
    # Held at the top, a little further back, as the blow gathers.
    yield LIFTED.but(hand_l=(.35, .1, 1.67), blade=(-.3, .6, .74), chest=(-11, 5, 18), spine=(-6, 2, 9), jaw=(26, 0, 0), hips=(.03, .07, -.06))


STRUCK = READY.but(hips=(-.02, -.14, -.12), hips_turn=(8, 0, -8), spine=(12, -2, -8), chest=(16, -5, -18), neck=(-4, 0, 8), head=(-16, 3, 14), jaw=(24, 0, 0),
                   hand_l=(.12, -.5, 1.16), blade=(-.62, -.62, -.1), flat=(0, -2, 1), elbow_l=(1, .3, -.25), hand_r=(-.42, .12, 1.0), elbow_r=(-.8, 1, 0), foot_l=(.16, .24, .13), toe_l=(20, 0, 14), foot_r=(-.13, -.3, .1))


def swing():
    low = STRUCK.but(hand_l=(-.1, -.42, .92), blade=(-.8, -.25, -.55), chest=(22, -7, -26), spine=(15, -2, -10), hips=(-.03, -.15, -.14), elbow_l=(1, .1, .1), jaw=(14, 0, 0))
    yield STRUCK
    yield STRUCK.to(low, .75)
    yield low
    yield low.but(hand_l=(-.12, -.38, .9), blade=(-.84, -.1, -.5), chest=(20, -6, -25), jaw=(8, 0, 0))
    yield low.to(READY, .4).but(blade=(-.55, -.6, .15), hand_l=(.06, -.42, .98))
    yield low.to(READY, .8).but(blade=(-.05, -.5, .8), hand_l=(.27, -.3, 1.02))


def stagger():
    thrown = READY.but(hips=(-.03, .13, -.09), hips_turn=(-8, -3, 6), spine=(-10, -4, 8), chest=(-16, -7, 16), neck=(-6, 0, 0), head=(-16, -10, 8), jaw=(32, 0, 0),
                       hand_l=(.52, .06, 1.4), blade=(.62, .25, .72), elbow_l=(.4, .6, -1), hand_r=(-.55, -.1, 1.3), elbow_r=(-.3, .6, -1), foot_l=(.2, .26, .1), foot_r=(-.15, -.1, .13), toe_r=(-22, 0, -12), toe_l=(0, 0, 20))
    slumped = READY.but(hips=(.02, .1, -.13), hips_turn=(6, 3, 0), spine=(14, 4, 0), chest=(18, 7, 4), neck=(10, 0, 0), head=(12, 8, -6), jaw=(18, 0, 0),
                        hand_l=(.4, -.2, .82), blade=(.45, -.45, -.55), hand_r=(-.34, -.26, .82), foot_l=(.2, .22, .1), foot_r=(-.16, -.12, .1), toe_l=(0, 0, 20))
    yield READY.to(thrown, .7).but(jaw=(20, 0, 0))
    yield thrown
    yield thrown.to(slumped, .65)
    yield slumped
    yield slumped.to(READY, .6)


def settle(points, centre, spin, push, mound, seconds, rng, step=1 / 600):
    """Drop a loose piece onto the floor, or onto a mound of others which is so
    high in the middle. Yields its place over time."""
    floor = lambda at: mound * np.exp(-((at[..., 0] / .3) ** 2 + ((at[..., 1] - .1) / .3) ** 2))
    rel = np.array([p - centre for p in points])
    if len(rel) > 160:
        # The outermost points in many directions stand for the whole.
        ways = rng.normal(size=(110, 3))
        rel = rel[np.unique(np.argmax(rel @ ways.T, axis=0))]
    inertia = np.eye(3) * (rel ** 2).sum(1).mean() - rel.T @ rel / len(rel) + np.eye(3) * 4e-4
    inverse0 = np.linalg.inv(inertia)
    x, v, w, q = np.array(centre), np.array(push, float), np.array(spin, float), Quaternion()
    for _ in range(int(seconds / step)):
        v[2] -= 9.81 * step
        rot = np.array(q.to_matrix())
        inverse, arms = rot @ inverse0 @ rot.T, rel @ rot.T
        for i in np.argsort(arms[:, 2] - floor(x + arms))[:6]:
            r = arms[i]
            if x[2] + r[2] < floor(x + r):
                at = v + np.cross(w, r)
                if at[2] < 0:
                    rn = np.cross(r, (0, 0, 1))
                    j = -(1.12 if at[2] < -.6 else 1) * at[2] / (1 + rn @ inverse @ rn)
                    slide = np.array([at[0], at[1], 0]); speed = np.linalg.norm(slide)
                    kick = np.array([0, 0, j])
                    if speed > 1e-5:
                        t = slide / speed; rt = np.cross(r, t)
                        kick = kick - t * min(.55 * j, speed / (1 + rt @ inverse @ rt))
                    v += kick; w += inverse @ np.cross(r, kick)
        deep = (floor(x + arms) - x[2] - arms[:, 2]).max()
        if deep > 0:
            x[2] += deep * .2
            v *= .988; w *= .978
        x = x + v * step
        if np.linalg.norm(w) > 1e-9:
            turn = Quaternion(Vector(w).normalized(), np.linalg.norm(w) * step)
            q = (turn @ q).normalized()
        yield Vector(x), q.copy()


# Times in the collapse, in seconds, that become frames of it.
FALLING = [.05, .15, .24, .33, .43, .55, .7, 1.6]


def fall(scene, rig, parts, first):
    """Come apart. Each bone's meshes become a loose piece, keyed over the
    frames from first; returns the pieces."""
    pose = READY.but(chest=(-4, -4, 8), head=(-14, -6, 6), hips=(0, .05, -.05), hand_l=(.46, -.1, 1.15), blade=(.6, -.1, .75), hand_r=(-.42, -.1, 1.1), jaw=(18, 0, 0))
    moves = pose.matrices()
    rng, pieces = np.random.default_rng(3), []
    owners = {}
    for bone, ob in parts:
        owners.setdefault(bone, []).append(ob)
    for bone, obs in owners.items():
        places = [moves[bone] @ v.co for ob in obs for v in ob.data.vertices]
        centre = sum(places, V(0, 0, 0)) / len(places)
        out = centre - V(0, .03, 0)
        push = (out.x * -.25 + rng.normal() * .12, out.y * .5 + .28 + rng.normal() * .1, rng.uniform(-.2, .3))
        spin = rng.normal(size=3) * (3.4 if bone not in ("chest", "pelvis") else 1.2)
        mound = 0 if bone in ("chest", "pelvis") or bone.startswith("foot") else rng.uniform(.02, .2)
        if bone == "chest":
            spin = np.array((-2.2, .7, .5))
        if bone == "sword":
            push, spin, mound = (-.55, .3, .4), (.6, 2.6, .5), .26
        drop = lambda *how: list(settle(places, centre, *how, FALLING[-1] + .01, np.random.default_rng(1)))
        if bone == "head":
            # Try until it comes to rest clear of the others, upright, and
            # looking at whoever did this.
            def liking(track):
                at, q = track[int(FALLING[-1] * 600)]
                return -2 * (q @ V(0, -1, 0)).y + .7 * (q @ V(0, 0, 1)).z - 4 * abs(at.x + .42) - 2 * abs(at.y + .12)
            track = max((drop(rng.uniform(-4, 4, 3), (rng.uniform(-.65, -.35), rng.uniform(-.35, 0), .5), .03) for _ in range(160)), key=liking)
        else:
            track = drop(spin, push, mound)
        hub = bpy.data.objects.new("Loose " + bone, None)
        hub.empty_display_size = .03
        hub.rotation_mode = 'QUATERNION'
        scene.collection.objects.link(hub)
        for k, t in enumerate(FALLING):
            hub.location, hub.rotation_quaternion = track[int(t * 600)]
            hub.keyframe_insert("location", frame=first + k)
            hub.keyframe_insert("rotation_quaternion", frame=first + k)
        for ob in obs:
            loose = bpy.data.objects.new("Loose " + ob.name, ob.data)
            scene.collection.objects.link(loose)
            loose.parent = hub
            loose.matrix_local = Matrix.Translation(-centre) @ moves[bone]
            pieces.append(loose)
    return pieces


def animate(scene, rig, parts):
    scene.timeline_markers.clear()
    frame = 1
    for (name, count), poses in zip(MOTIONS, [stand, walk, raise_sword, swing, stagger, None]):
        scene.timeline_markers.new(name, frame=frame)
        if poses:
            made = list(poses())
            assert len(made) == count, name
            for i, p in enumerate(made):
                key_pose(rig, p.matrices(), frame + i)
            frame += count
    pieces = fall(scene, rig, parts, frame)
    shown = [(ob, lambda f: f < frame) for _, ob in parts] + [(ob, lambda f: f >= frame) for ob in pieces]
    for ob, when in shown:
        for f in (1, frame - 1, frame):
            ob.hide_render = ob.hide_viewport = not when(f)
            ob.keyframe_insert("hide_render", frame=f)
            ob.keyframe_insert("hide_viewport", frame=f)
    scene.frame_start, scene.frame_end = 1, frame + len(FALLING) - 1


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts, for a foot that comes forward


def light_and_camera(scene):
    def lamp(name, power, size, at, colour):
        data = bpy.data.lights.new(name, 'AREA')
        data.energy, data.size, data.color = power, size, colour
        ob = bpy.data.objects.new(name, data)
        ob.location = at
        ob.rotation_euler = (V(0, 0, 1.1) - at).to_track_quat('-Z', 'Y').to_euler()
        scene.collection.objects.link(ob)
    # From the upper left, like all of the game's art.
    lamp("Key", 330, 1.0, V(-2.6, -3.2, 4.2), (1, .97, .9))
    lamp("Fill", 40, 3.0, V(3.5, -4, 1.0), (.8, .88, 1))
    lamp("Rim", 90, 1.0, V(2.4, 2.8, 3.2), (.85, .92, 1))
    cam = bpy.data.cameras.new("Sprite camera")
    ob = bpy.data.objects.new("Sprite camera", cam)
    ob.location, ob.rotation_euler = EYE, (math.pi / 2, 0, 0)
    cam.sensor_width = cam.sensor_height = 36
    cam.lens = 36 * -EYE.y / SPAN
    cam.shift_y = (SPAN / 2 - SOLE - EYE.z) / SPAN
    scene.collection.objects.link(ob)
    scene.camera = ob
    world = bpy.data.worlds.get(SCENE) or bpy.data.worlds.new(SCENE)
    world.use_nodes = True
    back = next(n for n in world.node_tree.nodes if n.type == 'BACKGROUND')
    back.inputs[0].default_value, back.inputs[1].default_value = (.55, .6, .7, 1), .22
    scene.world = world
    r = scene.render
    r.resolution_x = r.resolution_y = FRAME
    r.resolution_percentage = 100
    r.film_transparent = True
    r.fps = 10
    r.image_settings.file_format, r.image_settings.color_mode = 'PNG', 'RGBA'
    scene.view_settings.view_transform = 'Standard'
    try:
        r.engine = 'CYCLES'
        scene.cycles.samples, scene.cycles.use_denoising = 96, False
        scene.cycles.filter_width = 1.0
        scene.cycles.seed = 1
    except TypeError:
        pass  # Cycles is an add-on, and may be off; Eevee does well enough.


def build():
    old = bpy.data.scenes.get(SCENE)
    scene = bpy.data.scenes.new(SCENE)
    if bpy.context.window:
        bpy.context.window.scene = scene
    if old:
        for ob in list(old.collection.all_objects):
            bpy.data.objects.remove(ob)
        bpy.data.scenes.remove(old)
        bpy.data.orphans_purge(do_recursive=True)
    scene.name = SCENE
    parts = build_parts(Builder(scene))
    rig = build_rig(scene, parts)
    animate(scene, rig, parts)
    light_and_camera(scene)
    scene.frame_set(1)
    return scene


def option(name):
    args = sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else []
    return os.path.abspath(args[args.index(name) + 1]) if name in args else None


if __name__ == "__main__":
    made = build()
    if option("--blend"):
        bpy.ops.wm.save_as_mainfile(filepath=option("--blend"))
    if option("--sheet"):
        sys.path.insert(0, HERE)
        sys.dont_write_bytecode = True
        import sheet
        sheet.render(made, [n for _, n in MOTIONS], option("--sheet"))
