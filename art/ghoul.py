"""Builds the ghoul in Blender: its body, rags, rig and animation.

    blender --background --python art/ghoul.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). It has no weapon but its claws and teeth.
"""
import math
import os
import sys

import numpy as np
from mathutils import Matrix
from mathutils.bvhtree import BVHTree

# Blender does not look beside the script by itself.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
import studio
from studio import SIDES, V, about, box, curve, ellipsoid, loft, sided

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Moss": 0, "Brown": 30, "Red": 60, "Bone": 260, "Fire": 60}


def make_materials():
    make = studio.material
    gore = (.17, .008, .005)
    tips = [sided(WRIST, s) + palm_axes(s)[0] * .2 for _, s in SIDES]
    return {
        "Flesh": make("Flesh", (.036, .055, .026), (.15, .2, .1), (.012, .014, .008), .62, scale=9,
                      stains=[(gore, V(0, -.1, 1.59), .08), (gore, V(.064, -.09, 1.1), .1), (gore, V(.07, -.09, 1.02), .05), (gore, V(-.005, -.09, 1.43), .055)]),
        "Hands": make("Hands", (.035, .042, .02), (.10, .125, .06), (.014, .008, .005), .6, scale=16, stains=[(gore, p, .075) for p in tips]),
        "Hide": make("Hide", (.05, .02, .008), (.15, .065, .025), (.012, .006, .003), .85, scale=16),
        "Rope": make("Rope", (.09, .045, .018), (.2, .11, .045), (.02, .01, .005), .8, scale=40),
        "Gore": make("Gore", (.11, .004, .003), (.30, .014, .01), (.03, .002, .002), .3, scale=26),
        "Blood": make("Blood", (.10, .003, .002), (.16, .006, .004), (.08, .002, .002), .2, scale=8),
        "Mouth": make("Mouth", (.05, .003, .003), (.12, .007, .006), (.012, .001, .001), .4),
        "Teeth": make("Teeth", (.42, .34, .19), (.62, .53, .33), (.1, .05, .02), .5),
        "Claws": make("Claws", (.03, .022, .014), (.09, .068, .042), (.01, .007, .005), .4),
        "Eye": make("Eye", (1, .2, .008), (1, .24, .012), (1, .2, .008), .3, glow=.9),
        "Hollow": make("Hollow", (.012, .012, .008), (.02, .02, .012), (.004, .004, .003), 1),
    }


# The ghoul at rest -----------------------------------------------------------
# Upright, with its arms held off its sides and its palms to the back.

HIP, KNEE, ANKLE, TOES = V(.095, .01, .93), V(.112, -.02, .5), V(.115, .02, .10), V(.125, -.15, .03)
SHOULDER, ELBOW, WRIST = V(.185, .02, 1.44), V(.33, .06, 1.16), V(.46, 0, .88)
NAPE, HINGE = V(0, .015, 1.545), V(0, -.005, 1.645)
BIG = 1.12                              # how many times as big its head is as it is drawn below
RIBS, CAGE = V(0, .02, 1.32), V(.152, .108, .19)    # the middle of the chest, and its radii


def palm_axes(s):
    """Along the hand on side s, across it to the thumb, and out of the palm."""
    along = (sided(WRIST, s) - sided(ELBOW, s)).normalized()
    across = V(-s, 0, 0)
    across = (across - along * across.dot(along)).normalized()
    out = along.cross(across) * s
    return along, across, out if out.y > 0 else -out


def bones():
    """Name, parent, head and tail of every bone of the rig."""
    out = [("pelvis", None, V(0, .01, .95), V(0, .015, 1.05)), ("spine", "pelvis", V(0, .015, 1.05), V(0, .02, 1.2)), ("chest", "spine", V(0, .02, 1.2), V(0, .02, 1.47)),
           ("neck", "chest", V(0, .02, 1.47), NAPE), ("head", "neck", NAPE, V(0, .01, 1.83)), ("jaw", "head", NAPE + (HINGE - NAPE) * BIG, V(0, -.11, 1.555))]
    for n, s in SIDES:
        along = palm_axes(s)[0]
        shoulder, elbow, wrist, hip, knee, ankle, toes = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST, HIP, KNEE, ANKLE, TOES)]
        knuckles = wrist + along * .085
        out += [("upperarm." + n, "chest", shoulder, elbow), ("forearm." + n, "upperarm." + n, elbow, wrist), ("hand." + n, "forearm." + n, wrist, knuckles),
                ("claws." + n, "hand." + n, knuckles, knuckles + along * .1), ("thigh." + n, "pelvis", hip, knee), ("shin." + n, "thigh." + n, knee, ankle), ("foot." + n, "shin." + n, ankle, toes)]
    return out


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}

# How thick the body is about each bone, so that each moves what is nearest.
THICK = {"pelvis": .13, "spine": .11, "chest": .14, "neck": .055, "upperarm": .05, "forearm": .042, "thigh": .075, "shin": .05}


def weigh(points):
    """How much each bone moves some points on the skin."""
    p, out = np.array(points), {}
    for name, (_, a, b) in REST.items():
        kind = name.split(".")[0]
        if kind not in THICK:
            continue
        a, b = np.array(a), np.array(b)
        t = np.clip((p - a) @ (b - a) / ((b - a) @ (b - a)), 0, 1)
        w = (np.linalg.norm(p - a - t[:, None] * (b - a), axis=1) / THICK[kind] + .1) ** -6.0
        if "." in name:
            s = 1 if name.endswith("L") else -1
            side = p[:, 0] * s
            w *= np.clip((side - .12) / .06, 0, 1) if "arm" in kind else np.clip((side + .015) / .03, 0, 1) * np.clip((1.0 - p[:, 2]) / .1, 0, 1)
        out[name] = w
    total = sum(out.values())
    return {n: w / total for n, w in out.items()}


def sheet_of(rows):
    """A surface through rows of points, all as many."""
    n = len(rows[0])
    return [p for row in rows for p in row], [(i * n + k, i * n + k + 1, i * n + n + k + 1, i * n + n + k) for i in range(len(rows) - 1) for k in range(n - 1)]


def build_parts(b):
    parts, rng = [], np.random.default_rng(7)
    def part(bone, name, shapes, material, **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]
    def clothe(name, shapes, material, **kw):
        ob = part(None, name, shapes, material, **kw)
        parts[-1] = (weigh([v.co for v in ob.data.vertices]), ob)
        return ob

    # Skin and bone, melted together: a starved body with its ribs showing.
    body = [ellipsoid(V(0, .015, .96), (.13, .09, .095)), loft([V(0, .01, .93), V(0, .02, 1.05), V(0, .03, 1.15), V(0, .025, 1.24)], [(.118, .085), (.098, .07), (.1, .068), (.125, .085)], 20),
            ellipsoid(RIBS, CAGE), ellipsoid(V(0, .06, 1.4), (.15, .075, .1)), loft([V(-.185, .02, 1.455), V(-.09, .02, 1.485), V(0, .025, 1.49), V(.09, .02, 1.485), V(.185, .02, 1.455)], [.042, .05, .058, .05, .042]),
            loft([V(0, .035, 1.45), V(0, .025, 1.53), V(0, .015, 1.6)], [.062, .05, .052])]
    for i in range(6):
        # Ribs, sloping down to the front.
        z = 1.43 - .045 * i
        for _, s in SIDES:
            path = []
            for t in np.linspace(.22 + .05 * i, 1.75, 9):
                h = z + .035 * (t - .8)
                k = math.sqrt(max(.05, 1 - ((h - RIBS.z) / CAGE.z) ** 2))
                path.append(V(s * CAGE.x * k * math.sin(t), RIBS.y - CAGE.y * k * math.cos(t), h))
            body.append(loft(path, [.0125] * 9, 8, up=V(0, 0, 1)))
    for n, s in SIDES:
        shoulder, elbow, wrist, hip, knee, ankle = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST, HIP, KNEE, ANKLE)]
        body += [ellipsoid(shoulder, (.056, .056, .058)), loft([shoulder, shoulder.lerp(elbow, .4), shoulder.lerp(elbow, .85), elbow], [.046, .044, .032, .034]), ellipsoid(elbow, (.036, .04, .038)),
                 loft([elbow, elbow.lerp(wrist, .25), elbow.lerp(wrist, .7), wrist], [.034, .04, .027, .024]), loft([sided(V(.02, -.07, 1.47), s), sided(V(.1, -.05, 1.485), s), sided(V(.175, .0, 1.475), s)], [.014, .012, .014]),
                 ellipsoid(sided(V(.075, -.07, 1.385), s), (.06, .028, .042)), loft([sided(V(.052, .0, 1.6), s), sided(V(.018, -.045, 1.475), s)], [.014, .011]),
                 loft([hip, hip.lerp(knee, .35), hip.lerp(knee, .8), knee], [.082, .072, .048, .046]), ellipsoid(knee + V(0, -.012, 0), (.046, .046, .05)),
                 loft([knee, knee.lerp(ankle, .3) + V(0, .012, 0), knee.lerp(ankle, .75), ankle], [.043, .049, .029, .03])]
    skin = clothe("Body", body, "Flesh", fuse=.009, cut=[(V(.062, -.075, 1.12), (.05, .06, .062), (0, .3, 0))])

    # What should be inside, coming out of the belly.
    loops = [[V(.035, -.03, 1.15), V(.06, -.062, 1.155), V(.092, -.03, 1.14)], [V(.028, -.03, 1.12), V(.06, -.074, 1.125), V(.097, -.035, 1.105)],
             [V(.03, -.03, 1.09), V(.056, -.07, 1.095), V(.088, -.03, 1.08)], [V(.05, -.055, 1.1), V(.066, -.088, 1.065), V(.062, -.094, 1.01), V(.074, -.088, .975)]]
    clothe("Entrails", [loft(curve(p, 6), [.0165] * (6 * len(p) - 5), 10, up=V(.3, .2, 1)) for p in loops] + [ellipsoid(V(.062, -.02, 1.12), (.05, .03, .06))], "Gore")

    # A strip of hide over its right shoulder, laid on the skin, and torn along its edges.
    tree = BVHTree.FromPolygons([v.co for v in skin.data.vertices], [tuple(f.vertices) for f in skin.data.polygons])
    def lay(p, way, lift):
        hit, normal, _, _ = tree.ray_cast(p, way)
        return hit + normal * lift if hit else None
    rows = []
    stops = [(V(-.035, -1, z), V(0, 1, 0)) for z in np.linspace(.93, 1.44, 22)] + [(V(-.1, y, 2), V(0, 0, -1)) for y in (-.035, 0, .035, .065)] + [(V(-.1, 1, z), V(0, -1, 0)) for z in np.linspace(1.44, 1.0, 18)]
    for i, (p, way) in enumerate(stops):
        middle = -.062 - .052 * min(1, i / 21)
        left, right = .06 + rng.uniform(-.012, .012), .056 + rng.uniform(-.014, .014)
        row = [lay(V(middle + x, p.y, p.z), way, .013 + rng.uniform(-.002, .003)) for x in np.linspace(-left, right, 9)]
        # Past the edge of the body it hangs from the nearest point that is not.
        held = [k for k in range(9) if row[k] and (not rows or (row[k] - rows[-1][k]).length < .09)]
        row = [row[min(held, key=lambda h: abs(h - k))].copy() if held else rows[-1][k].copy() for k in range(9)]
        rows.append(row)
    clothe("Strap", [sheet_of(rows)], "Hide")

    # A rag round its hips, in tatters below.
    n, rows = 60, []
    hem = [.60 + .05 * math.cos(2 * a) + .05 * abs(math.sin(4.5 * a + 1)) + rng.uniform(-.035, .035) for a in [2 * math.pi * k / n for k in range(n)]]
    for i in range(12):
        t, row = i / 11, []
        for k in range(n + 1):
            a = 2 * math.pi * k / n
            fold = 1 + .07 * t * math.sin(9 * a + 2 * math.sin(3 * a))
            row.append(V((.146 + .05 * t ** .6) * fold * math.sin(a), .012 - (.108 + (.085 if math.cos(a) > 0 else .04) * t ** .5) * fold * math.cos(a), 1.0 + (hem[k % n] - 1.0) * t))
        rows.append(row)
    rag = part(None, "Rag", [sheet_of(rows)], "Hide")
    p = np.array([v.co for v in rag.data.vertices])
    sway = np.clip((.985 - p[:, 2]) / .2, 0, .92)
    left = np.clip(.5 + p[:, 0] / .14, 0, 1)
    parts[-1] = ({"pelvis": 1 - sway, "thigh.L": sway * left, "thigh.R": sway * (1 - left)}, rag)
    ring = [V(.15 * math.sin(a), .012 - .112 * math.cos(a), .995 + .006 * math.sin(3 * a)) for a in [2 * math.pi * k / 36 for k in range(37)]]
    part("pelvis", "Rope", [loft(ring, [.0125] * 37, 8, up=V(0, 0, 1)), loft([V(-.02, -.1, .99), V(-.028, -.125, .93), V(-.024, -.135, .86)], [.011, .009, .007], 8), ellipsoid(V(-.02, -.1, .995), (.02, .016, .018))], "Rope")

    # A bald head: deep sockets under a scowl, high cheeks, and no lips.
    head = [ellipsoid(V(0, .015, 1.74), (.089, .106, .098)), ellipsoid(V(0, -.04, 1.67), (.066, .066, .08)), ellipsoid(V(0, -.072, 1.628), (.046, .036, .024)), ellipsoid(V(0, -.105, 1.662), (.012, .013, .022)),
            loft([V(0, .02, 1.53), V(0, .012, 1.6), V(0, .02, 1.68)], [.048, .05, .06])]
    for _, s in SIDES:
        head += [loft([V(0, -.096, 1.7), sided(V(.034, -.096, 1.715), s), sided(V(.068, -.064, 1.728), s)], [.015, .0165, .012]), ellipsoid(sided(V(.057, -.062, 1.655), s), (.021, .032, .013)),
                 loft([sided(V(.08, .012, 1.69), s), sided(V(.094, .02, 1.705), s), sided(V(.101, .03, 1.728 - .012 * s), s)], [(.022, .012), (.02, .008), (.009, .004)], up=V(1, 0, 0)),
                 loft([sided(V(.05, -.0, 1.63), s), sided(V(.062, -.03, 1.655), s)], [.018, .015])]
    part("head", "Head", head, "Flesh", fuse=.006, cut=[(sided(V(.035, -.108, 1.686), s), (.024, .034, .0175), (0, -.2 * s, 0)) for _, s in SIDES] + [(sided(V(.0065, -.119, 1.65), s), (.005, .012, .009)) for _, s in SIDES])
    for n, s in SIDES:
        part("head", "Eye." + n, [ellipsoid(sided(V(.035, -.083, 1.686), s), (.017, .013, .0115))], "Eye")
    def teeth(z, tall, wide, deep, count):
        out = []
        for i in range(count):
            a = (i / (count - 1) - .5) * 2.3
            top = V(wide * math.sin(a), -.052 - deep * math.cos(a), z)
            long = tall * (1.5 if i in (1, count - 2) else rng.uniform(.75, 1.1))
            out.append(loft([top, top + V(0, -.002, long * .55), top + V(0, .003, long)], [.0068, .0058, .001], 8))
        return out
    part("head", "Palate", [ellipsoid(V(0, -.055, 1.612), (.043, .05, .016))], "Mouth")
    part("head", "Upper teeth", teeth(1.616, -.024, .038, .05, 8), "Teeth")
    jaw = [loft([sided(V(.058, .0, 1.632), s), sided(V(.055, -.035, 1.583), s), sided(V(.034, -.083, 1.562), s), V(0, -.098, 1.559)], [.014, .015, .015, .017]) for _, s in SIDES]
    part("jaw", "Jaw", jaw + [ellipsoid(V(0, -.045, 1.562), (.045, .05, .011))], "Flesh", fuse=.006)
    part("jaw", "Tongue", [ellipsoid(V(0, -.05, 1.576), (.03, .046, .011), (.12, 0, 0))], "Mouth")
    part("jaw", "Lower teeth", teeth(1.57, .022, .035, .044, 7), "Teeth")
    # It has been eating.
    part("jaw", "Drips", [loft([V(x, -.108, 1.56), V(x * 1.1, -.106, 1.56 - d)], [.0075, .004], 8) for x, d in ((-.02, .035), (.012, .05))], "Gore")
    for bone, ob in parts:
        if bone in ("head", "jaw"):
            for v in ob.data.vertices:
                v.co = NAPE + (v.co - NAPE) * BIG

    for n, s in SIDES:
        along, across, out = palm_axes(s)
        wrist, knuckles = REST["hand." + n][1:]
        at = lambda base, a, c, o: base + along * a + across * c + out * o
        part("hand." + n, "Hand." + n, [loft([at(wrist, -.02, 0, 0), at(wrist, .02, 0, 0), at(wrist, .06, 0, .002), at(wrist, .09, 0, 0)], [(.024, .024), (.032, .02), (.042, .019), (.04, .015)], up=out),
                                         loft([at(wrist, .025, .02, .005), at(wrist, .055, .052, .014), at(wrist, .088, .07, .022)], [.016, .013, .011], 8)], "Hands", fuse=.006)
        fingers, nails = [], [loft([at(wrist, .084, .068, .021), at(wrist, .108, .078, .032), at(wrist, .128, .078, .046)], [.0095, .007, .001], 8)]
        for i in range(4):
            c, long = (i - 1.5) * -.0225, [1, 1.12, 1.06, .85][i]
            joints = [at(knuckles, -.008, c, 0), at(knuckles, .045 * long, c * 1.3, -.004), at(knuckles, .088 * long, c * 1.5, .006)]
            fingers += [loft(joints, [.0125, .0105, .0095], 8), ellipsoid(joints[1], (.0135,) * 3, rings=6, segments=8)]
            nails.append(loft([at(knuckles, .083 * long, c * 1.48, .005), at(knuckles, .112 * long, c * 1.56, .014), at(knuckles, .14 * long, c * 1.58, .034)], [.0095, .0075, .001], 8))
        part("claws." + n, "Fingers." + n, fingers, "Hands")
        part("claws." + n, "Claws." + n, nails[1:], "Claws")
        part("hand." + n, "Thumb claw." + n, nails[:1], "Claws")

        ankle, toes = sided(ANKLE, s), sided(TOES, s)
        foot = [ellipsoid(ankle + V(0, .022, -.05), (.032, .04, .042)), loft([ankle + V(0, 0, .02), ankle + V(0, .015, -.045)], [.031, .034]), loft([ankle + V(0, .03, -.06), toes + V(0, .03, 0)], [(.034, .025), (.044, .02)], up=V(0, 0, 1)), loft([ankle + V(0, .01, .01), ankle.lerp(toes, .45) + V(0, 0, .008), toes + V(0, .02, 0)], [(.03, .03), (.036, .028), (.046, .02)], up=V(0, 0, 1))]
        foot += [loft([toes + V((i - 2) * .019, .02, 0), toes + V((i - 2) * .022, -.015, .002), toes + V((i - 2) * .023, -.04 + .006 * abs(i - 1.5), -.01)], [.013, .012, .009], 8) for i in range(5)]
        part("foot." + n, "Foot." + n, foot, "Hands", fuse=.007)
        part("foot." + n, "Toe claws." + n, [loft([toes + V((i - 2) * .023, -.035, -.004), toes + V((i - 2) * .024, -.066, -.02)], [.008, .001], 8) for i in range(5)], "Claws")
    return parts


# Rig -------------------------------------------------------------------------

class Pose(studio.Upright):
    """wrist bends a hand towards its palm, then twists it, and curl closes the
    claws of both hands."""
    rest = REST
    start = dict(
        hips=(0, .06, -.1), hips_turn=(8, 0, 0), spine=(14, 0, 0), chest=(14, 0, 0), neck=(-4, 0, 0), head=(-26, 0, 0), jaw=(14, 0, 0),
        hand_l=(.39, -.3, .86), hand_r=(-.37, -.4, .96), elbow_l=(.75, .8, -.5), elbow_r=(-.75, .8, -.5), wrist_l=(-10, 0, 0), wrist_r=(-20, 0, 0), curl=(28, 34, 0),
        foot_l=(.17, .08, .1), foot_r=(-.16, -.1, .1), toe_l=(0, 0, 16), toe_r=(0, 0, -14), knee_l=(.3, -1, 0), knee_r=(-.28, -1, 0))

    def grip(self, n, elbow, wrist, moves):
        along, across, out = palm_axes(1 if n == "L" else -1)
        bend, twist, _ = self.at["wrist_" + n.lower()]
        return super().grip(n, elbow, wrist, moves) @ Matrix.Rotation(math.radians(twist if n == "L" else -twist), 3, along) @ Matrix.Rotation(math.radians(bend), 3, along.cross(out))

    def matrices(self):
        m = super().matrices()
        for i, (n, s) in enumerate(SIDES):
            along, _, out = palm_axes(s)
            m["claws." + n] = m["hand." + n] @ about(REST["claws." + n][1], Matrix.Rotation(math.radians(self.at["curl"][i]), 4, along.cross(out)))
        return m


# Motion ----------------------------------------------------------------------

READY = Pose()


def stand():
    """Swaying, and working its claws."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.012 * c, .06, -.1 + .006 * a), chest=(14 - 2 * a, 1.5 * c, 0), head=(-26 + 2 * a, -4 * c, 5 * c), jaw=(14 + 5 * a, 0, 0),
                        hand_l=(.39 + .006 * c, -.3, .86 + .014 * a), hand_r=(-.37 + .006 * c, -.4, .96 - .014 * a), curl=(28 + 12 * a, 34 - 12 * a, 0))


def walk():
    """A shamble, one leg dragging, with its claws out in front."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def foot(phase, x, high):
            # On the ground for half the time, going back, then swung forward.
            y, lift = -.24 * math.cos(phase), max(0, -math.sin(phase))
            tip = 20 * lift * math.cos(phase) - 14 * max(0, math.cos(phase)) ** 3 + 26 * max(0, -math.cos(phase)) ** 3
            return (x, y, .1 + high * lift + .045 * max(0, tip / 26)), (tip, 0, 12 if x > 0 else -16)
        (fl, tl), (fr, tr) = foot(a, .13, .12), foot(a + math.pi, -.14, .05)
        c, s, s2 = math.cos(a), math.sin(a), math.cos(2 * a)
        yield READY.but(hips=(.03 * s, .03, -.115 - .018 * s2), hips_turn=(10, 4 * s, 9 * c), spine=(15, -2 * s, -5 * c), chest=(15, -6 * s, -10 * c), head=(-30, 7 * s, 6 * c), jaw=(18 + 6 * s2, 0, 0),
                        foot_l=fl, foot_r=fr, toe_l=tl, toe_r=tr, hand_l=(.36, -.5 + .1 * c, 1.12 + .07 * s), hand_r=(-.34, -.54 - .1 * c, 1.24 - .06 * s), elbow_l=(.6, .3, -1), elbow_r=(-.6, .3, -1),
                        wrist_l=(-25 + 12 * c, 0, 0), wrist_r=(-25 - 12 * c, 0, 0), curl=(24 + 10 * s, 24 - 10 * s, 0))


# Drawn up to its full height, with both arms flung wide.
REARED = READY.but(hips=(.02, .1, -.05), hips_turn=(-4, 0, 4), spine=(-8, 0, 4), chest=(-12, 3, 6), neck=(6, 0, 0), head=(8, -4, -8), jaw=(40, 0, 0), hand_l=(.5, -.06, 1.74), hand_r=(-.53, -.14, 1.6),
                   elbow_l=(1, .5, -.5), elbow_r=(-1, .5, -.5), wrist_l=(-10, 70, 0), wrist_r=(-10, 70, 0), curl=(16, 16, 0), foot_l=(.19, .16, .1), foot_r=(-.17, -.12, .1))


def rear():
    drawn = READY.but(hips=(0, .1, -.13), spine=(10, 0, 0), chest=(6, 0, 4), head=(-20, 0, -4), jaw=(24, 0, 0), hand_l=(.5, -.2, 1.24), hand_r=(-.5, -.26, 1.16), wrist_l=(-20, 0, 0), curl=(20, 20, 0))
    yield READY.to(drawn, .7)
    yield drawn.to(REARED, .45)
    yield drawn.to(REARED, .9)
    yield REARED.but(jaw=(46, 0, 0), curl=(8, 8, 0))
    yield REARED.but(jaw=(50, 0, 0), chest=(-15, 4, 8), spine=(-10, 0, 5), hand_l=(.47, .0, 1.77), hand_r=(-.52, -.08, 1.65), curl=(4, 4, 0), hips=(.02, .12, -.07))


# Fallen upon the viewer, with its claws raking down and across.
RAKED = READY.but(hips=(0, -.16, -.15), hips_turn=(14, 0, -6), spine=(16, 0, -5), chest=(18, 0, -8), neck=(-6, 0, 4), head=(-46, 0, 8), jaw=(34, 0, 0), hand_l=(.3, -.62, 1.56), hand_r=(-.52, -.5, 1.22),
                  elbow_l=(1, .3, -.2), elbow_r=(-1, .4, -.6), wrist_l=(-20, 60, 0), wrist_r=(-15, 50, 0), curl=(34, 30, 0), foot_l=(.17, .26, .13), toe_l=(22, 0, 16), foot_r=(-.15, -.3, .1))


def rake():
    low = RAKED.but(hips=(-.02, -.17, -.18), chest=(24, -3, -16), spine=(18, -2, -8), head=(-48, 4, 16), jaw=(26, 0, 0), hand_l=(-.22, -.58, .9), hand_r=(-.5, -.3, .8), elbow_l=(.7, .5, -.4), elbow_r=(-.4, 1, -.4), wrist_l=(10, 0, 0), wrist_r=(0, 0, 0), curl=(50, 40, 0))
    yield RAKED
    yield RAKED.to(low, .65)
    yield low
    yield low.but(jaw=(18, 0, 0), hand_l=(-.24, -.54, .82), hand_r=(-.5, -.26, .78))
    yield low.to(READY, .45)
    yield low.to(READY, .8)


def stagger():
    """Knocked back, and then doubled up over its belly."""
    thrown = READY.but(hips=(-.04, .16, -.09), hips_turn=(-8, -4, 8), spine=(-10, -5, 8), chest=(-14, -8, 12), neck=(-4, 0, 0), head=(-14, -12, 10), jaw=(42, 0, 0), hand_l=(.6, -.16, 1.36), hand_r=(-.6, -.2, 1.24),
                       elbow_l=(.5, .6, -1), elbow_r=(-.4, .6, -1), wrist_l=(-35, 0, 0), wrist_r=(-35, 0, 0), curl=(6, 6, 0), foot_l=(.21, .28, .1), foot_r=(-.15, -.08, .14), toe_r=(-24, 0, -14))
    doubled = READY.but(hips=(.02, .12, -.2), hips_turn=(12, 3, 0), spine=(22, 4, 0), chest=(22, 6, 6), head=(-14, 10, -8), jaw=(26, 0, 0), hand_l=(.12, -.34, .92), hand_r=(-.36, -.34, .76), wrist_l=(20, 0, 0), curl=(50, 30, 0),
                        foot_l=(.2, .22, .1), foot_r=(-.17, -.12, .1))
    yield READY.to(thrown, .7).but(jaw=(28, 0, 0))
    yield thrown
    yield thrown.to(doubled, .65)
    yield doubled
    yield doubled.to(READY, .6)


def fall():
    """To its knees, then over onto its side, facing whoever did this."""
    struck = READY.but(hips=(.03, .14, -.14), hips_turn=(-6, 4, -6), spine=(-10, 4, -6), chest=(-12, 8, -10), head=(-20, 10, -8), jaw=(46, 0, 0), hand_l=(.58, -.16, 1.3), hand_r=(-.52, -.24, 1.2),
                       elbow_l=(.5, .6, -1), elbow_r=(-.4, .6, -1), wrist_l=(-30, 0, 0), wrist_r=(-30, 0, 0), curl=(8, 8, 0), foot_l=(.2, .24, .1), foot_r=(-.16, 0, .1))
    knelt = READY.but(hips=(.06, .06, -.47), hips_turn=(4, -4, 0), spine=(14, -5, 0), chest=(18, -6, 0), head=(-4, -8, 4), jaw=(30, 0, 0), hand_l=(.36, -.2, .56), hand_r=(-.42, -.24, .5), wrist_l=(0, 0, 0), wrist_r=(-30, 0, 0), curl=(30, 20, 0),
                      foot_l=(.24, .4, .08), foot_r=(-.12, .4, .08), toe_l=(75, 0, 10), toe_r=(75, 0, -10), knee_l=(.3, -1, -.6), knee_r=(-.3, -1, -.6))
    down = READY.but(hips=(.14, .02, -.79), hips_turn=(0, -88, 0), spine=(8, 2, 0), chest=(8, 4, 0), neck=(4, -4, 0), head=(-4, 4, 0), jaw=(30, 0, 0), hand_l=(-.36, -.42, .1), hand_r=(-1.0, -.28, .07), elbow_l=(.3, -.7, .8), elbow_r=(-.3, -1, .2),
                     wrist_l=(0, 0, 0), wrist_r=(-10, 0, 0), curl=(24, 30, 0), foot_l=(.78, .12, .14), foot_r=(.86, .28, .07), toe_l=(30, 60, 0), toe_r=(40, -80, 0), knee_l=(-.1, -1, .3), knee_r=(0, -1, .05))
    # Further off as it goes down, so that the blood in front of it can be seen.
    def back(p, y):
        return p.but(**{k: p.at[k] + V(0, y, 0) for k in ("hips", "hand_l", "hand_r", "foot_l", "foot_r")})
    knelt, down = back(knelt, .1), back(down, .42)
    yield READY.to(struck, .8)
    yield struck.to(knelt, .45).but(jaw=(44, 0, 0))
    yield knelt
    yield back(knelt.but(hips=(.04, .04, -.56), hips_turn=(4, -30, 0), spine=(12, -8, 0), chest=(12, -10, 0), hand_l=(.2, -.34, .74), hand_r=(-.72, -.26, .3), foot_l=(.34, .38, .1), foot_r=(.02, .4, .08), elbow_r=(-1, .4, .1)), .2)
    yield knelt.to(down, .72).but(hips=(.1, .36, -.7), hips_turn=(2, -66, 0), hand_r=(-.94, .06, .1))
    yield down.but(chest=(4, 8, 0), head=(-8, 10, 0), hand_l=(-.3, -.04, .2))
    yield down.but(head=(-2, 2, 0), jaw=(26, 0, 0))
    yield down


# Blood under it, as shares of the full pool, for each frame of the fall.
POOL = [0, 0, 0, 0, 0, .5, .8, 1]


def animate(scene, b, rig):
    end = studio.key_motions(scene, rig, bones(), [stand, walk, rear, rake, stagger, fall])
    blood = b.mesh("Pool", [ellipsoid(V(0, 0, 0), (.62, .42, .006)), ellipsoid(V(-.45, -.06, 0), (.3, .26, .006)), ellipsoid(V(.4, -.05, 0), (.26, .22, .006))], "Blood")
    blood.location = V(-.12, .2, 0)
    studio.bleed(blood, end, POOL)
    studio.go_dark(b.materials["Eye"], end)


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts, for a foot that comes forward


def build():
    scene = studio.new_scene("Ghoul")
    b = studio.Builder(scene, make_materials())
    rig = studio.build_rig(scene, "Ghoul rig", bones(), build_parts(b))
    animate(scene, b, rig)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, SOLE)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
