"""What the scripts for all the creatures share: shapes, materials, rigs, lights
and running from the command line. Units are metres, and creatures face -Y,
towards the camera, so +X is on the viewer's right. One frame of the timeline is
one sprite, and markers show where each motion starts.
"""
import math
import os
import sys

import bpy
import numpy as np
from mathutils import Euler, Matrix, Vector

# Motions in the order of a sheet's rows, with how many frames each has. The
# game's 'Motion' must agree.
MOTIONS = [("Stand", 4), ("Walk", 8), ("Raise", 5), ("Swing", 6), ("Stagger", 5), ("Fall", 8)]
# And for those that also run past the viewer, facing left, and away.
RUNNING = MOTIONS + [("Pass", 8), ("Flee", 8)]

SIDES = [("L", 1), ("R", -1)]           # as the creature has them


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


def surface(rows):
    """A surface through rows of points, all as many."""
    n = len(rows[0])
    return [p for row in rows for p in row], [(i * n + k, i * n + k + 1, i * n + n + k + 1, i * n + n + k) for i in range(len(rows) - 1) for k in range(n - 1)]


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
    """Makes meshes for a scene. Those of materials in flat are not smoothed, and
    "Hollow" is the material of holes."""

    def __init__(self, scene, materials, flat=()):
        self.scene, self.materials, self.flat = scene, materials, flat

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
        me.polygons.foreach_set("use_smooth", [material not in self.flat] * len(me.polygons))
        # Where each vertex was at rest, for textures to hold on to.
        rest = me.attributes.new("rest", 'FLOAT_VECTOR', 'POINT')
        rest.data.foreach_set("vector", np.array([v.co for v in me.vertices], dtype=np.float32).ravel())
        return ob


def material(name, dark, light, grime, rough, metal=0.0, scale=14.0, under=None, glow=0.0, stains=()):
    """Mottled between two colours, with grime in the creases. under is a colour for
    the belly, and the heights (at rest) between which it gives way to the others.
    stains are blots with ragged edges, each a colour, a place (at rest) and a radius."""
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
    if under:
        colour, low, high = under
        part, span, belly = n.new('ShaderNodeSeparateXYZ'), n.new('ShaderNodeMapRange'), n.new('ShaderNodeMix')
        belly.data_type = 'RGBA'
        pair = [s for s in belly.inputs if s.type == 'RGBA']
        pair[0].default_value = (*colour, 1)
        span.inputs['From Min'].default_value, span.inputs['From Max'].default_value = low, high
        link(rest.outputs['Vector'], part.inputs[0])
        link(part.outputs['Z'], span.inputs['Value'])
        link(span.outputs[0], belly.inputs[0])
        link(ramp.outputs[0], pair[1])
        last = [s for s in belly.outputs if s.type == 'RGBA'][0]
    else:
        last = ramp.outputs[0]
    for colour, centre, radius in stains:
        far, ragged, edge, blot = n.new('ShaderNodeVectorMath'), n.new('ShaderNodeMath'), n.new('ShaderNodeMapRange'), n.new('ShaderNodeMix')
        far.operation, ragged.operation, blot.data_type = 'DISTANCE', 'MULTIPLY_ADD', 'RGBA'
        far.inputs[1].default_value = centre
        ragged.inputs[1].default_value = radius * 2
        edge.inputs['From Min'].default_value, edge.inputs['From Max'].default_value = radius * 2.1, radius * 1.8
        pair = [s for s in blot.inputs if s.type == 'RGBA']
        pair[1].default_value = (*colour, 1)
        link(rest.outputs['Vector'], far.inputs[0])
        link(noise.outputs[0], ragged.inputs[0])
        link(far.outputs['Value'], ragged.inputs[2])
        link(ragged.outputs[0], edge.inputs['Value'])
        link(edge.outputs[0], blot.inputs[0])
        link(last, pair[0])
        last = [s for s in blot.outputs if s.type == 'RGBA'][0]
    link(last, colours[1])
    if glow:
        bsdf.inputs['Emission Color'].default_value, bsdf.inputs['Emission Strength'].default_value = (*light, 1), glow
    link(ao.outputs['AO'], mix.inputs[0])
    link([s for s in mix.outputs if s.type == 'RGBA'][0], bsdf.inputs['Base Color'])
    bsdf.inputs['Roughness'].default_value = rough
    bsdf.inputs['Metallic'].default_value = metal
    link(bsdf.outputs[0], out.inputs[0])
    m.diffuse_color = (*light, 1)
    return m


def fur(b, skin, stuff, count, rng, lie, wide):
    """Tufts all over a mesh, of some material, and where each of their vertices is
    rooted. lie is given a place and some roughness to add to the way that the fur
    grows there, which it returns with how long the fur is."""
    me = skin.data
    area = np.array([f.area for f in me.polygons])
    verts, faces, roots, tints = [], [], [], []
    for i in rng.choice(len(area), count, p=area / area.sum()):
        f = me.polygons[int(i)]
        corners = [me.vertices[k].co for k in f.vertices]
        mix = rng.dirichlet(np.ones(len(corners)))
        at = sum((c * float(m) for c, m in zip(corners, mix)), V(0, 0, 0))
        n = f.normal
        flow, long = lie(at, V(*(rng.normal(size=3) * .22)))
        flow = (flow - n * flow.dot(n)).normalized()
        long = long * rng.uniform(.6, 1.25)
        across = flow.cross(n) * (wide * rng.uniform(.8, 1.3))
        k = len(verts)
        root, middle = at - n * .003, at + flow * long * .5 + n * long * .2
        verts += [root - across, root + across, middle + across * .8, middle - across * .8, at + flow * long + n * long * .16]
        faces += [(k, k + 1, k + 2, k + 3), (k + 3, k + 2, k + 4)]
        # Each tuft is all one colour, and not quite that of its neighbours.
        roots += [at] * 5
        tints += [at + V(*(rng.normal(size=3) * .02))] * 5
    ob = b.mesh(skin.name + " tufts", [(verts, faces)], stuff)
    ob.data.attributes["rest"].data.foreach_set("vector", np.array(tints, np.float32).ravel())
    return ob, roots


# Rigs ------------------------------------------------------------------------

def nearest(points, rest, soft, apart, below):
    """How much each bone in rest moves some points: mostly the nearest, and less
    sharply so if soft is more. Legs, whose names end with a side, do not pull on the
    other side, nor on what is high up: apart has how far out they begin to and over
    how much, and below how high they no longer do and over how much."""
    p, out = np.array(points), {}
    for name, (_, a, b) in rest.items():
        a, b = np.array(a), np.array(b)
        t = np.clip((p - a) @ (b - a) / ((b - a) @ (b - a)), 0, 1)
        d = np.linalg.norm(p - a - t[:, None] * (b - a), axis=1)
        w = (d + soft) ** -4.0
        if "." in name:
            s = 1 if name.endswith("L") else -1
            w = w * np.clip((p[:, 0] * s - apart[0]) / apart[1], 0, 1) * np.clip((below[0] - p[:, 2]) / below[1], 0, 1)
        out[name] = w
    total = sum(out.values())
    return {n: w / total for n, w in out.items()}


def build_rig(scene, name, bones, parts):
    """An armature of bones, each a name, parent, head and tail, moving parts, each
    a bone and an object. Instead of a bone, a part may have a dictionary of how
    much each bone moves each vertex."""
    arm = bpy.data.armatures.new(name)
    rig = bpy.data.objects.new(name, arm)
    scene.collection.objects.link(rig)
    bpy.context.view_layer.objects.active = rig
    bpy.ops.object.mode_set(mode='EDIT')
    for bone, parent, head, tail in bones:
        e = arm.edit_bones.new(bone)
        e.head, e.tail = head, tail
        if parent:
            e.parent = arm.edit_bones[parent]
    bpy.ops.object.mode_set(mode='OBJECT')
    rig.show_in_front, arm.display_type = True, 'STICK'
    for bone, ob in parts:
        for one, weights in (bone if isinstance(bone, dict) else {bone: None}).items():
            group = ob.vertex_groups.new(name=one)
            if weights is None:
                group.add(range(len(ob.data.vertices)), 1, 'REPLACE')
            else:
                for i in np.nonzero(weights > .01)[0]:
                    group.add([int(i)], float(weights[i]), 'REPLACE')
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


def turned(a):
    """A turn by some degrees about each axis, X first."""
    return Euler([math.radians(x) for x in a], 'XYZ').to_matrix().to_4x4()


def about(p, turn):
    """A turn about a point."""
    return Matrix.Translation(p) @ turn @ Matrix.Translation(-p)


def reach(rest, moves, upper, lower, target, towards):
    """Bend a limb of two bones so that its end is at a target, adding both to moves.
    Returns where its joint and end are."""
    a0, b0, c0 = rest[upper][1], rest[lower][1], rest[lower][2]
    a = moves[rest[upper][0]] @ a0
    b, c = two_bones(a, target, (b0 - a0).length, (c0 - b0).length, towards)
    hinge0, hinge = (b0 - a0).cross(c0 - a0), (b - a).cross(c - a)
    for name, p0, q0, p, q in [(upper, a0, b0, a, b), (lower, b0, c0, b, c)]:
        rot = frame_of(q - p, hinge) @ frame_of(q0 - p0, hinge0).transposed()
        moves[name] = Matrix.Translation(p) @ rot.to_4x4() @ Matrix.Translation(-p0)
    return b, c


class Pose:
    """Where everything is, by name, beginning from what start says."""
    start = {}

    def __init__(self, **kw):
        self.at = {k: V(*v) for k, v in {**self.start, **kw}.items()}

    def but(self, **kw):
        return type(self)(**{**self.at, **kw})

    def to(self, other, t):
        return type(self)(**{k: a.lerp(other.at[k], t) for k, a in self.at.items()})


class Upright(Pose):
    """A creature on two legs. The limbs are worked out from where its body, hands
    and feet are. Angles are degrees (nod forward, lean to the viewer's right,
    turn), and hands and ankles are places. rest has the parent, head and tail of
    each bone."""
    rest = {}

    def grip(self, n, elbow, wrist, moves):
        """How the hand on side n is turned: here, as the forearm is."""
        return moves["forearm." + n].to_3x3()

    def matrices(self):
        """Every bone's place, as a matrix that moves it there from rest."""
        g, m, rest = self.at, {}, self.rest
        m["pelvis"] = Matrix.Translation(g["hips"]) @ about(rest["pelvis"][1], turned(g["hips_turn"]))
        for b in ("spine", "chest", "neck", "head", "jaw"):
            m[b] = m[rest[b][0]] @ about(rest[b][1], turned(g[b]))
        for n, _ in SIDES:
            k = n.lower()
            e, w = reach(rest, m, "upperarm." + n, "forearm." + n, g["hand_" + k], g["elbow_" + k])
            m["hand." + n] = Matrix.Translation(w) @ self.grip(n, e, w, m).to_4x4() @ Matrix.Translation(-rest["hand." + n][1])
            _, a = reach(rest, m, "thigh." + n, "shin." + n, g["foot_" + k], g["knee_" + k])
            m["foot." + n] = Matrix.Translation(a) @ turned(g["toe_" + k]) @ Matrix.Translation(-rest["foot." + n][1])
        return m


class Armed(Upright):
    """One with something in its left hand, moved by the bone that held names. blade
    is the way that it points, and flat turns the flat of it to face some way (0
    leaves it to the forearm)."""
    held = None

    def grip(self, n, elbow, wrist, moves):
        if n == "R":
            return super().grip(n, elbow, wrist, moves)
        # The blade says how the hand is turned, and the forearm the rest.
        return frame_of(self.at["blade"].normalized(), (wrist - elbow).normalized() + self.at["flat"]) @ frame_of(V(0, -1, 0), V(0, 0, -1)).transposed()

    def matrices(self):
        m = super().matrices()
        m[self.held] = m["hand.L"]
        return m


def paw_at(rest, s, dy=0.0, dz=0.0, dx=0.0):
    """A place for a paw on side s, some way from where it rests."""
    return sided(rest + V(dx, dy, dz), s)


class Beast(Pose):
    """A creature on four legs. Angles are degrees (nose down, lean to its left, turn
    to the viewer's right). at, heading and roll place the whole animal, rolling
    about its middle, and the rest is seen as it sees itself: paws are places for its
    heels and wrists. tail has the angle of its root, and curl what each bone of it
    adds. rest has the parent, head and tail of each bone."""
    rest, middle, splay = {}, V(0, .05, .2), (.45, .5)

    def matrices(self):
        """Every bone's place, as a matrix that moves it there from rest."""
        g, m, rest = self.at, {}, self.rest
        place = Matrix.Translation(g["at"]) @ turned(g["heading"]) @ about(self.middle, turned(g["roll"]))
        m["hips"] = place @ Matrix.Translation(g["hips"]) @ about(rest["hips"][1], turned(g["hips_turn"]))
        for b in ("belly", "chest", "neck", "head", "jaw"):
            m[b] = m[rest[b][0]] @ about(rest[b][1], turned(g[b]))
        for i, b in enumerate(b for b in rest if b.startswith("tail")):
            # wave is how far it swings to the side, and where in a swing it is.
            swing = g["wave"].x * math.sin(math.radians(g["wave"].y) - i * .8)
            bend = g["tail"] if i == 0 else g["curl"]
            m[b] = m[rest[b][0]] @ about(rest[b][1], turned(bend + V(0, 0, swing)))

        def limb(upper, lower, end, target, towards, tilt):
            _, c = reach(rest, m, upper, lower, place @ target, place.to_3x3() @ towards)
            m[end] = Matrix.Translation(c) @ place.to_3x3().to_4x4() @ turned(tilt) @ Matrix.Translation(-rest[lower][2])

        for i, (n, s) in enumerate(SIDES):
            k = n.lower()
            # A tilt has one angle for the left paw and one for the right.
            limb("thigh." + n, "shin." + n, "hindpaw." + n, g["hind_" + k], V(s * self.splay[0], -1, .1), (g["hind_tilt"][i], 0, 0))
            limb("arm." + n, "forearm." + n, "forepaw." + n, g["fore_" + k], V(s * self.splay[1], 1, 0), (g["fore_tilt"][i], 0, 0))
        return m


def key_motions(scene, rig, bones, motions):
    """Key every frame of some motions, in the order of RUNNING, each a function
    that yields poses. Returns the frame after its fall."""
    scene.timeline_markers.clear()
    frame = 1
    for (name, count), poses in zip(RUNNING, motions):
        scene.timeline_markers.new(name, frame=frame)
        made = list(poses())
        assert len(made) == count, name
        for i, p in enumerate(made):
            key_pose(rig, bones, p.matrices(), frame + i)
        frame += count
    scene.frame_start, scene.frame_end = 1, frame - 1
    return 1 + sum(n for _, n in MOTIONS)


def bleed(blood, end, shares):
    """Grow a pool of blood over the frames before end, by shares of its full size."""
    first = end - len(shares)
    for f, share in [(1, 0)] + [(first + i, s) for i, s in enumerate(shares)] + [(end, 0)]:
        blood.scale = (max(.01, share), max(.01, share), 1)
        blood.hide_render = blood.hide_viewport = share == 0
        for path in ("scale", "hide_render", "hide_viewport"):
            blood.keyframe_insert(path, frame=f)


def go_dark(material, end):
    """Put out what glows, over the last frames before end."""
    glow = next(n for n in material.node_tree.nodes if n.type == 'BSDF_PRINCIPLED').inputs['Emission Strength']
    lit = glow.default_value
    for f, share in [(1, 1), (end - 5, 1), (end - 4, .3), (end - 3, 0), (end - 1, 0), (end, 1)]:
        glow.default_value = lit * share
        glow.keyframe_insert("default_value", frame=f)


def key_pose(rig, bones, moves, frame):
    """Turn matrices that move bones from rest into keys on their channels."""
    for name, parent, _, _ in bones:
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


# Scenes ----------------------------------------------------------------------

def light_and_camera(scene, span, frame, eye, sole=0.0, look=None):
    """Lamps, and a camera at eye that sees span metres in frame pixels. It looks
    level, from sole below the ground up, or else straight at look."""
    def lamp(name, power, size, at, colour):
        data = bpy.data.lights.new(name, 'AREA')
        data.energy, data.size, data.color = power, size, colour
        ob = bpy.data.objects.new(name, data)
        ob.location = at
        ob.rotation_euler = ((look or V(0, 0, 1.1)) - at).to_track_quat('-Z', 'Y').to_euler()
        scene.collection.objects.link(ob)
    # From the upper left, like all of the game's art.
    lamp("Key", 330, 1.0, V(-2.6, -3.2, 4.2), (1, .97, .9))
    lamp("Fill", 40, 3.0, V(3.5, -4, 1.0), (.8, .88, 1))
    lamp("Rim", 90, 1.0, V(2.4, 2.8, 3.2), (.85, .92, 1))
    cam = bpy.data.cameras.new("Sprite camera")
    ob = bpy.data.objects.new("Sprite camera", cam)
    ob.location, ob.rotation_euler = eye, (look - eye).to_track_quat('-Z', 'Y').to_euler() if look else (math.pi / 2, 0, 0)
    cam.sensor_width = cam.sensor_height = 36
    cam.lens = 36 * ((look - eye).length if look else -eye.y) / span
    cam.shift_y = 0 if look else (span / 2 - sole - eye.z) / span
    scene.collection.objects.link(ob)
    scene.camera = ob
    world = bpy.data.worlds.get(scene.name) or bpy.data.worlds.new(scene.name)
    world.use_nodes = True
    back = next(n for n in world.node_tree.nodes if n.type == 'BACKGROUND')
    back.inputs[0].default_value, back.inputs[1].default_value = (.55, .6, .7, 1), .22
    scene.world = world
    r = scene.render
    r.resolution_x = r.resolution_y = frame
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


def new_scene(name):
    """A scene of our own, instead of any of the same name."""
    old = bpy.data.scenes.get(name)
    scene = bpy.data.scenes.new(name)
    if bpy.context.window:
        bpy.context.window.scene = scene
    if old:
        for ob in list(old.collection.all_objects):
            bpy.data.objects.remove(ob)
        bpy.data.scenes.remove(old)
        bpy.data.orphans_purge(do_recursive=True)
    scene.name = name
    return scene


def option(name):
    args = sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else []
    return os.path.abspath(args[args.index(name) + 1]) if name in args else None


def main(build, ramps, motions=MOTIONS):
    """Build a scene, then save it or render its sheet, as the options say."""
    scene = build()
    if option("--blend"):
        bpy.ops.wm.save_as_mainfile(filepath=option("--blend"))
    if option("--sheet"):
        import sheet
        sheet.render(scene, [n for _, n in motions], option("--sheet"), ramps)
