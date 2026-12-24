"""Builds the wraith in Blender: its shroud, hands, rig and animation.

    blender --background --python art/wraith.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). There is nothing in the shroud but eyes and the bones
of its arms. It has no legs; the rig's only move the end of the shroud about.
"""
import math
import os
import sys

import numpy as np

# Blender does not look beside the script by itself.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
import skeleton
import studio
from robes import cape, hood, robe_at, set_down, show, sink, sleeve, weigh_cape, weigh_robe
from skeleton import ELBOW, NAPE, WRIST
from studio import SIDES, V, ellipsoid, loft, sided, surface

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Grey": 0, "Sky": 40, "Bone": 30}


def make_materials():
    make = studio.material
    mist = ((.46, .60, .76), .0, .85)
    return {
        "Shroud": make("Shroud", (.03, .032, .037), (.15, .158, .17), (.008, .008, .01), .9, scale=8, under=mist),
        "Cowl": make("Cowl", (.04, .042, .048), (.19, .198, .21), (.01, .01, .012), .9, scale=9),
        "Bone": make("Bone", (.36, .31, .22), (.62, .57, .45), (.07, .05, .03), .7),
        "Hollow": make("Hollow", (.003, .003, .004), (.005, .005, .006), (.002, .002, .002), 1),
        "Eye": make("Eye", (.4, .66, .92), (.46, .72, .96), (.4, .66, .92), .3, glow=1),
        "Mist": make("Mist", (.15, .17, .19), (.34, .39, .44), (.12, .14, .16), .9, scale=5, glow=.1),
    }


# The wraith at rest ----------------------------------------------------------

def bones():
    return skeleton.bones()[:-1]


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}

# The shape of its shroud, as in robes.py: it comes to an end instead of a hem.
CUT = [(1.53, .072, .07, .015, 0), (1.49, .12, .085, .018, 0), (1.44, .18, .11, .02, .01), (1.36, .185, .125, .015, .03), (1.2, .165, .12, .012, .05), (1.0, .16, .125, .01, .07),
       (.75, .175, .15, .015, .10), (.5, .155, .14, .02, .13), (.25, .105, .1, .03, .16), (.02, .045, .045, .04, .16)]


def build_parts(b):
    """Every mesh with what carries it, and those of them that are cloth."""
    parts, cloth, rng = [], [], np.random.default_rng(4)
    def part(bone, name, shapes, material="Bone", **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]
    def sew(name, shapes, material, weigh):
        ob = part(None, name, shapes, material)
        parts[-1] = (weigh([v.co for v in ob.data.vertices]), ob)
        cloth.append(ob)

    n = 80
    round_ = [math.pi * (2 * k / n - 1) for k in range(n + 1)]
    hem = [max(.03, .34 + .2 * math.sin(4 * a + 1) + rng.uniform(-.14, .14)) for a in round_[:-1]]
    hem.append(hem[0])
    sew("Shroud", [surface([[robe_at(a, 1.53 + (hem[k] - 1.53) * t, 0, CUT) for k, a in enumerate(round_)] for t in np.linspace(0, 1, 42)])], "Shroud", weigh_robe)
    # Strips torn loose all round it, each to a point.
    strips = []
    for i in range(34):
        a, top, end = rng.uniform(-math.pi, math.pi), rng.uniform(.55, 1.25), rng.uniform(.0, .3)
        wide, sway, out = rng.uniform(.018, .034), rng.uniform(-.35, .35), rng.uniform(.012, .07)
        rows = []
        for t in np.linspace(0, 1, 16):
            z, w = top + (end - top) * t, wide * (1 - t ** 2.2) + .002
            at = robe_at(a + sway * t + .12 * math.sin(7 * t + i), z, .006 + out * t, CUT)
            across = V(math.cos(a), math.sin(a), 0)
            rows.append([at - across * w, at + V(math.sin(a), -math.cos(a), 0) * w * .35, at + across * w])
        strips.append(surface(rows))
    sew("Strips", strips, "Shroud", weigh_robe)

    ragged = [rng.uniform(-.05, .05) for _ in round_[:-1]]; ragged.append(ragged[0])
    sew("Cape", [surface([[cape(a, t * (1 + ragged[k] * t), long=.3, point=.06) for k, a in enumerate(round_)] for t in np.linspace(0, 1, 16)])], "Cowl", weigh_cape)
    head = lambda points: {"head": np.ones(len(points))}
    rim = hood(peak=.08, wide=.15, tall=.185)
    sew("Hood", [surface(rim), loft(rim[0], [.017] * len(rim[0]), 8, up=V(0, 1, 0))], "Cowl", head)
    # What is in the hood: nothing.
    part("head", "Void", [ellipsoid(V(0, .045, 1.69), (.112, .11, .15))], "Hollow")
    for m, s in SIDES:
        part("head", "Eye." + m, [ellipsoid(sided(V(.044, -.085, 1.705), s), (.0235, .012, .0115), (0, s * -.3, 0))], "Eye")

        E, W = sided(ELBOW, s), sided(WRIST, s)
        o = V(s * .0145, 0, 0)
        part("forearm." + m, "Forearm." + m, [skeleton.shaft(E + V(0, .008, .008) - o, W - o * .9, .0105, .021, .015, -o * .5), skeleton.shaft(E + o * .8, W + o * .9, .0115, .017, .019, o * .7)])
        fingers = part("hand." + m, "Hand." + m, skeleton.hand(W, s, grip=False) + [
            loft([W + V(-s * .03, y * 1.5, -.07 - .088 * long), W + V(-s * .044, y * 1.62, -.105 - .1 * long), W + V(-s * .07, y * 1.62, -.13 - .108 * long)], [.0085, .007, .0012], 8, up=V(.3, 1, .2))
            for y, long in ((-.03, .9), (-.01, 1.05), (.01, 1), (.03, .8))])
        for v in fingers.data.vertices:
            v.co = W + (v.co - W) * 1.3
        turns, rows, weigh = sleeve(m, s, rng, end=1.7, wide=.13, rag=.2)
        sew("Sleeve." + m, [surface(rows)], "Cowl", weigh)
    return parts, cloth


# Motion ----------------------------------------------------------------------

class Pose(studio.Upright):
    """loose has bones that have come away, by where they are now."""
    rest = REST
    start = dict(
        hips=(0, 0, .0), hips_turn=(4, 0, 0), spine=(3, 0, 0), chest=(8, 0, 0), neck=(6, 0, 0), head=(-6, 0, 0), jaw=(0, 0, 0),
        hand_l=(.36, -.26, .98), hand_r=(-.36, -.26, .98), elbow_l=(.8, .7, -.2), elbow_r=(-.8, .7, -.2),
        foot_l=(.1, .1, .1), foot_r=(-.1, .1, .1), toe_l=(0, 0, 0), toe_r=(0, 0, 0), knee_l=(0, -1, 0), knee_r=(0, -1, 0))
    loose = {}

    def matrices(self):
        m = super().matrices()
        m.update(self.loose)
        return m

    def trail(self, x=0.0, y=0.0, z=0.0, bend=0.0):
        """With the end of its shroud somewhere, and curved to the side."""
        return self.but(foot_l=(.1 + x, .1 + y, .1 + z), foot_r=(-.1 + x, .1 + y, .1 + z), knee_l=(bend, -1, 0), knee_r=(bend, -1, 0))


READY = Pose()


def stand():
    """Hanging in the air, never quite still."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.012 * c, 0, .015 * a), chest=(8 - 2 * a, 1.5 * c, 0), head=(-6 + 2 * a, -2 * c, 4 * c), hand_l=(.36 + .015 * c, -.26, .98 + .03 * a), hand_r=(-.36 + .015 * c, -.26, .98 - .03 * a)).trail(-.07 * c, .05 * a, .03, -c)


def walk():
    """Leaning into its flight, reaching out, with the shroud streaming behind."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        c, s = math.cos(a), math.sin(a)
        yield READY.but(hips=(.025 * s, -.06, .02 * math.cos(2 * a)), hips_turn=(12, 3 * s, 4 * c), spine=(8, 0, -2 * c), chest=(12, -2 * s, -4 * c), neck=(4, 0, 0), head=(-24, 2 * s, 3 * c),
                        hand_l=(.3 + .03 * s, -.52 - .05 * c, 1.2 + .06 * s), hand_r=(-.3 + .03 * s, -.52 + .05 * c, 1.2 - .06 * s), elbow_l=(1, .3, -.5), elbow_r=(-1, .3, -.5)).trail(-.11 * s, .3 + .04 * c, .07, -1.2 * s)


# Drawn up as tall as it can, with its claws over its head.
REARED = READY.but(hips=(0, .08, .07), hips_turn=(-8, 0, 0), spine=(-8, 0, 0), chest=(-12, 0, 0), neck=(-4, 0, 0), head=(14, 0, 0), hand_l=(.56, -.1, 1.82), hand_r=(-.56, -.1, 1.82), elbow_l=(1, .3, -.4), elbow_r=(-1, .3, -.4)).trail(0, -.12, .05)


def rear():
    gather = READY.but(hips=(0, .05, -.04), chest=(14, 0, 0), head=(-14, 0, 0), hand_l=(.5, -.24, 1.24), hand_r=(-.5, -.24, 1.24), elbow_l=(1, .4, -.5), elbow_r=(-1, .4, -.5)).trail(.05, .04, .02, .6)
    yield READY.to(gather, .7)
    yield gather.to(REARED, .45)
    yield gather.to(REARED, .85)
    yield REARED
    yield REARED.but(hand_l=(.52, -.04, 1.87), hand_r=(-.52, -.04, 1.87), chest=(-16, 0, 0), head=(18, 0, 0), hips=(0, .1, .085)).trail(-.05, -.15, .06, -.5)


# Both hands through whoever is there.
RAKED = READY.but(hips=(0, -.2, -.02), hips_turn=(16, 0, 0), spine=(12, 0, 0), chest=(18, 0, 0), neck=(2, 0, 0), head=(-36, 0, 0), hand_l=(.17, -.72, 1.3), hand_r=(-.17, -.7, 1.24), elbow_l=(1, .2, -.4), elbow_r=(-1, .2, -.4)).trail(0, .34, .08)


def rake():
    through = RAKED.but(hand_l=(.16, -.74, .93), hand_r=(-.13, -.72, .84), chest=(26, 0, -6), elbow_l=(1, .5, .3), elbow_r=(-1, .5, .3)).trail(.08, .28, .04, .6)
    yield RAKED
    yield RAKED.to(through, .75)
    yield through
    yield through.to(READY, .3).trail(.1, .2, .04, .8)
    yield through.to(READY, .65).trail(.04, .14, .03, .4)
    yield through.to(READY, .9)


def stagger():
    """Blown about like washing."""
    blown = READY.but(hips=(-.06, .16, .03), hips_turn=(-14, -10, 12), spine=(-10, -8, 8), chest=(-14, -10, 14), neck=(-6, 0, 0), head=(-10, -14, 10), hand_l=(.6, -.14, 1.5), hand_r=(-.62, -.02, 1.3), elbow_l=(.6, .5, -.9), elbow_r=(-.6, .5, -.8)).trail(.26, -.16, .14, 1.2)
    folded = READY.but(hips=(.04, .12, -.08), hips_turn=(12, 6, -4), spine=(16, 5, 0), chest=(22, 6, 0), neck=(10, 0, 0), head=(6, 8, -8), hand_l=(.26, -.3, 1.06), hand_r=(-.2, -.34, 1.16), elbow_l=(1, .3, -.3), elbow_r=(-1, .3, -.3)).trail(-.16, .16, .05, -1)
    yield READY.to(blown, .65)
    yield blown
    yield blown.to(folded, .6)
    yield folded
    yield folded.to(READY, .6).trail(-.06, .1, .03, -.4)


BACK = .32      # how far off its shroud sinks, so that all of the heap is above the edge of the picture


def fall():
    """What held it up goes out of it, and it is only an old shroud."""
    struck = READY.but(hips=(0, .1, .06), hips_turn=(-8, 0, 0), spine=(-10, 0, 0), chest=(-18, 0, 0), neck=(-8, 0, 0), head=(-20, 6, 0), hand_l=(.6, -.06, 1.6), hand_r=(-.62, -.04, 1.66), elbow_l=(.7, .5, -.8), elbow_r=(-.7, .5, -.8)).trail(.1, -.1, .1, .8)
    def sunk(p, z, y, x=0.0):
        """All of it, down through the floor; see 'sink'."""
        return p.but(hips=(x, y, -z), foot_l=(.12, y + .03, .1 - z), foot_r=(-.12, y - .03, .1 - z))
    yield READY.to(struck, .75)
    yield struck
    yield sunk(struck, .26, .2).but(hand_l=(.58, .02, 1.36), hand_r=(-.6, .04, 1.44))
    yield sunk(struck, .62, .28).but(hand_l=(.56, .1, .84), hand_r=(-.58, .1, .92), chest=(-4, 6, 0), head=(-6, 10, 0))
    def heap(deep, head, tilt, arms):
        p = sunk(READY, deep, BACK).but(hand_l=(.6, .1, arms), hand_r=(-.61, .08, arms), chest=(10, 8, 0), elbow_l=(.4, 1, .1), elbow_r=(-.4, 1, .1))
        p.loose = {"head": set_down("head", NAPE, head, tilt)}
        return p
    yield heap(.96, V(-.02, .16, .5), (6, 14, 0), .3)
    yield heap(1.14, V(-.04, .08, .27), (24, 22, 6), .12)
    yield heap(1.2, V(-.06, .04, .16), (40, 30, 10), .08)
    yield heap(1.22, V(-.07, .02, .13), (46, 34, 12), .07)


# How much is left of the height of the shroud, for each frame of the fall.
HEIGHT = [1, 1, 1, .95, .9, .85, .8, .75]


def smoke(b, first):
    """What was in the shroud, going up as flecks of mist that thin out. The last frame
    has none, as it is of what stays on the floor."""
    rng = np.random.default_rng(6)
    flecks = [(rng.normal() * .17, rng.normal() * .08, rng.uniform(0, .75), rng.uniform(.6, 1.5), rng.uniform(.008, .023), rng.uniform(0, 6.3)) for _ in range(260)]
    for k, (low, size) in {2: (.8, .7), 3: (.6, 1), 4: (.45, 1), 5: (.62, .85), 6: (.9, .7)}.items():
        up = k - 2
        shapes = [ellipsoid(V(x * (1 + .22 * up) + .05 * math.sin(turn + up + 4 * z), .2 + y, low + z * (.9 + .1 * up) + .05 * fast * up), (r * size, r * size, r * size * 1.7), rings=6, segments=8)
                  for i, (x, y, z, fast, r, turn) in enumerate(flecks) if i % 6 >= up]
        show(b.mesh(f"Smoke {k}", shapes, "Mist"), [(1, False), (first + k, True), (first + k + 1, False)])


def animate(scene, b, rig, parts, cloth):
    end = studio.key_motions(scene, rig, bones(), [stand, walk, rear, rake, stagger, fall])
    first = end - len(HEIGHT)
    sink(scene, cloth, first, HEIGHT, BACK)
    smoke(b, first)
    # The rest of it only fades, its eyes last.
    for bone, ob in parts:
        if ob not in cloth:
            show(ob, [(1, True), (first + (6 if ob.name.startswith("Eye") else 5 if ob.name.startswith("Void") else 4), False)])


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts


def build():
    scene = studio.new_scene("Wraith")
    b = studio.Builder(scene, make_materials())
    parts, cloth = build_parts(b)
    rig = studio.build_rig(scene, "Wraith rig", bones(), parts)
    animate(scene, b, rig, parts, cloth)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, SOLE)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
