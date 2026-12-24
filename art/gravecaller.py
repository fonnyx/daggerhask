"""Builds the gravecaller in Blender: its bones, robes, staff, rig and animation.

    blender --background --python art/gravecaller.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). It wears bits of those it has dug up, and one of them is
on its staff.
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
from robes import cape, hood, robe_at, show, sink, sleeve, smooth, staff_at, weigh_cape, weigh_robe
from skeleton import ELBOW, FIST, NAPE, WRIST
from studio import SIDES, V, curve, ellipsoid, loft, sided, surface

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Moss": 0, "Bone": 0, "Leaf": 60, "Brown": 40}


def make_materials():
    make = studio.material
    return {
        "Bone": make("Bone", (.33, .28, .17), (.62, .55, .38), (.06, .045, .022), .7),
        "Teeth": make("Teeth", (.6, .52, .36), (.8, .74, .58), (.12, .08, .04), .5),
        "Hollow": make("Hollow", (.012, .012, .008), (.02, .02, .012), (.004, .004, .003), 1),
        "Robe": make("Robe", (.020, .031, .017), (.075, .105, .056), (.007, .010, .006), .85, scale=8),
        "Hood": make("Hood", (.028, .040, .022), (.10, .135, .072), (.008, .012, .007), .85, scale=9),
        "Hide": make("Hide", (.05, .024, .01), (.15, .075, .032), (.014, .007, .003), .85, scale=18),
        "Wood": make("Wood", (.06, .03, .013), (.17, .09, .038), (.02, .009, .004), .75, scale=22),
        "Eye": make("Eye", (.30, .62, .07), (.36, .7, .1), (.3, .6, .07), .3, glow=.9),
        "Flame": make("Flame", (.14, .33, .035), (.27, .5, .075), (.12, .3, .03), .5, scale=20, glow=.55),
    }


# The gravecaller at rest -----------------------------------------------------

def bones():
    return skeleton.bones("staff")


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}

TOP = FIST + V(0, -.56, 0)              # of its staff, where the skull sits


def flame(at, up, size, rng):
    """Tongues of fire about a place, reaching up."""
    shapes = [ellipsoid(at, (size * .42,) * 3)]
    for _ in range(11):
        out = V(*rng.normal(size=3)).normalized() * size * .4
        long = size * rng.uniform(.7, 1.5)
        shapes.append(loft([at + out * .3, at + out + up * long * .35, at + out * .8 + up * long * .75, at + out * .35 + up * long * 1.15], [size * .2, size * .25, size * .14, .001], 7, up=V(.3, 1, .2)))
    return shapes


def build_parts(b):
    """Every mesh with what carries it, and those of them that are cloth."""
    parts, cloth, rng = [], [], np.random.default_rng(21)
    def part(bone, name, shapes, material="Bone", **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]
    def sew(name, shapes, material, weigh=weigh_robe):
        ob = part(None, name, shapes, material)
        parts[-1] = (weigh([v.co for v in ob.data.vertices]), ob)
        cloth.append(ob)
    rigid = lambda bone: lambda points: {bone: np.ones(len(points))}

    skeleton.add_skull(part)
    skeleton.add_neck(part)
    for n, s in SIDES:
        E, W = sided(ELBOW, s), sided(WRIST, s)
        o = V(s * .0145, 0, 0)
        part("forearm." + n, "Forearm." + n, [skeleton.shaft(E + V(0, .008, .008) - o, W - o * .9, .0105, .021, .015, -o * .5), skeleton.shaft(E + o * .8, W + o * .9, .0115, .017, .019, o * .7)])
        ob = part("hand." + n, "Hand." + n, skeleton.hand(W, s, grip=n == "L"))
        for v in ob.data.vertices:
            v.co = W + (v.co - W) * (1 if n == "L" else 1.15)
        part("head", "Eye." + n, [ellipsoid(sided(V(.0405, -.084, 1.692), s), (.0135, .011, .0135))], "Eye")

    n = 88
    round_ = [math.pi * (2 * k / n - 1) for k in range(n + 1)]        # with its seam at the back
    hem = [max(.02, .07 + .04 * math.sin(3 * a + 2) + rng.uniform(-.06, .07)) for a in round_[:-1]]
    hem.append(hem[0])
    sew("Robe", [surface([[robe_at(a, 1.53 + (hem[k] - 1.53) * t) for k, a in enumerate(round_)] for t in np.linspace(0, 1, 46)])], "Robe")
    # A rope round its waist, with an end hanging and finger bones tied to it.
    rope = lambda a, z: robe_at(a, z, .012)
    sew("Rope", [loft([rope(a, 1.055 - .02 * math.cos(a)) for a in np.linspace(-math.pi, math.pi, 61)], [.0145 if i % 2 else .0115 for i in range(61)], 8, up=V(0, 0, 1)),
                 loft([rope(-.35 - .1 * t, 1.04 - .36 * t) for t in np.linspace(0, 1, 21)], [.0125 if i % 2 else .010 for i in range(21)], 8)], "Hide")
    sew("Pouch", [ellipsoid(rope(.75, .98), (.05, .032, .058)), ellipsoid(rope(.75, 1.025), (.03, .02, .016))], "Hide")
    charms = []
    for a in (-.75, -.1, .15, .42):
        top, long = rope(a, 1.03), .10 + .035 * math.sin(9 * a)
        charms.append(skeleton.shaft(top + V(0, -.012, -.02), rope(a, 1.01 - long) + V(0, -.008, 0), .0068, .0115, .0125))
    sew("Charms", charms, "Bone")

    # A hide over its shoulders, and a deep hood.
    ragged = [rng.uniform(-.09, .09) for _ in round_[:-1]]; ragged.append(ragged[0])
    sew("Hide", [surface([[cape(a, t * (1 + ragged[k] * t), long=.21, point=.05) for k, a in enumerate(round_)] for t in np.linspace(0, 1, 14)])], "Hide", weigh_cape)
    rim = hood(peak=.045, wide=.158, tall=.185, front=-.085, back=.2, middle=1.715)
    sew("Hood", [surface(rim), loft(rim[0], [.0145] * len(rim[0]), 8, up=V(0, 1, 0))], "Hood", rigid("head"))
    # Somebody's ribs, standing up behind its head.
    ribs = []
    for s in (1, -1):
        for k, (x, out, tall) in enumerate([(.06, .10, .47), (.115, .19, .42), (.165, .27, .33), (.205, .33, .22)]):
            path = [V(s * x, .115 - .015 * k, 1.44), V(s * (x + out * .55), .19, 1.47 + tall * .3), V(s * (x + out * .92), .175, 1.47 + tall * .68), V(s * (x + out * .8), .12, 1.47 + tall)]
            pts = curve(path, 6)
            ribs.append(loft(pts, [float(np.interp(i / (len(pts) - 1), [0, .6, 1], [.0165, .0145, .003])) for i in range(len(pts))], 8, up=V(0, 1, 0)))
    part("chest", "Ribs", ribs)
    # Teeth and knuckles on a string, and a small skull in the middle of them.
    string = lambda a: V(.125 * math.sin(a), -.09 - .085 * math.cos(a), 1.40 - .10 * math.cos(a))
    beads = [ellipsoid(string(a), (.0135, .0125, .017 if i % 2 else .012), rings=8, segments=10) for i, a in enumerate(np.linspace(-1.35, 1.35, 13)) if i != 6]
    sew("Necklace", beads + [ellipsoid(string(0) + V(0, -.012, -.012), (.033, .026, .034)), ellipsoid(string(0) + V(0, -.018, -.046), (.021, .018, .016))], "Bone", rigid("chest"))
    sew("Sockets", [ellipsoid(string(0) + V(x, -.036, -.014), (.0095, .006, .0105)) for x in (-.0125, .0125)], "Hollow", rigid("chest"))

    for n, s in SIDES:
        _, rows, weigh_sleeve = sleeve(n, s, rng, rag=.16)
        sew("Sleeve." + n, [surface(rows)], "Robe", weigh_sleeve)

    # The staff, made along its bone: -Y is up.
    up = lambda d, x=0.0, z=0.0: FIST + V(x, -d, z)
    knots = np.linspace(-1.1, .53, 30)
    part("staff", "Staff", [loft([up(d, .010 * math.sin(8 * d + 1), .008 * math.cos(6 * d)) for d in knots], [.0165 + .0035 * math.sin(29 * d) + .006 * float(smooth(d, .3, .5)) for d in knots], 10, up=V(0, 0, 1))], "Wood")
    part("staff", "Binding", [loft([up(d) for d in np.linspace(.39, .5, 12)], [.031 if i % 2 else .026 for i in range(12)], 10, up=V(0, 0, 1))], "Hide")
    held = []
    skeleton.add_skull(lambda bone, name, shapes, material="Bone", **kw: held.append(part("staff", "Held " + name.lower(), shapes, material, **kw)) or held[-1])
    held.append(part("staff", "Held eyes", [ellipsoid(NAPE + (sided(V(.0405, -.09, 1.692), s) - NAPE), (.021, .016, .02)) for _, s in SIDES], "Eye"))
    for ob in held:
        for v in ob.data.vertices:
            d = (v.co - NAPE) * .66
            v.co = TOP + V(d.x, -d.z, d.y)
    lit = [part("staff", "Fire on the staff", flame(TOP + V(0, -.115, .0), V(0, -1, 0), .15, rng), "Flame"),
           part("hand.R", "Fire in its hand", flame(sided(WRIST, -1) + V(.03, -.03, -.12), V(0, -.25, -1), .11, rng), "Flame")]
    return parts, cloth, lit


# Rig -------------------------------------------------------------------------

class Pose(studio.Armed):
    """loose has bones that have come away, by where they are now."""
    rest, held = REST, "staff"
    start = dict(
        hips=(0, .02, -.05), hips_turn=(4, 0, 0), spine=(9, 0, 0), chest=(14, 0, 0), neck=(12, 0, 0), head=(-32, 0, 0), jaw=(4, 0, 0),
        hand_l=(.42, -.34, 1.14), hand_r=(-.34, -.36, 1.0), blade=(.05, -.04, 1), flat=(0, 0, 0), elbow_l=(.7, .8, -.5), elbow_r=(-.7, .8, -.4),
        foot_l=(.11, .03, .1), foot_r=(-.11, -.03, .1), toe_l=(0, 0, 10), toe_r=(0, 0, -10), knee_l=(.1, -1, 0), knee_r=(-.1, -1, 0))
    loose = {}

    def matrices(self):
        m = super().matrices()
        m.update(self.loose)
        return m


# Motion ----------------------------------------------------------------------

READY = Pose()


def stand():
    """Muttering, and stirring the air with its free hand."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.008 * c, .02, -.05 + .005 * a), chest=(14 - 2 * a, 1.5 * c, 0), head=(-32 + 3 * a, -3 * c, 4 * c), jaw=((4, 16, 7, 20)[i], 0, 0), hand_r=(-.36 + .06 * c, -.42, 1.12 + .06 * a), blade=(.05 + .015 * c, -.04, 1), elbow_r=(-1, .5, -.5))


def walk():
    """Shuffling, with its weight on the staff at every other step."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def foot(phase, x):
            y, lift = -.17 * math.cos(phase), max(0, -math.sin(phase))
            return (x, y, .1 + .06 * lift), (12 * lift * math.cos(phase), 0, 8 if x > 0 else -8)
        (fl, tl), (fr, tr) = foot(a, .1), foot(a + math.pi, -.1)
        c, s = math.cos(a), math.sin(a)
        yield READY.but(hips=(.02 * s, .02, -.06 - .012 * math.cos(2 * a)), hips_turn=(5, 2.5 * s, 5 * c), spine=(10, 0, -2 * c), chest=(15, -3 * s, -5 * c), head=(-34, 2 * s, 3 * c), foot_l=fl, foot_r=fr, toe_l=tl, toe_r=tr,
                        hand_l=(.42 + .01 * s, -.36 - .08 * c, 1.14 + .06 * max(0, -s)), blade=(.05 + .04 * s, -.04 - .12 * c, 1), hand_r=(-.32, -.36 + .06 * c, 1.0 + .02 * s), jaw=(5 + 4 * abs(s), 0, 0))


# Calling up whoever lies there: staff and hand on high, both alight.
CALLING = READY.but(hips=(0, .05, -.01), hips_turn=(-3, 0, 2), spine=(-6, 0, 2), chest=(-9, 0, 3), neck=(2, 0, 0), head=(2, 0, -3), jaw=(30, 0, 0), hand_l=(.47, -.16, 1.44), blade=(.12, .02, 1), elbow_l=(1, .4, -.4),
                    hand_r=(-.44, -.2, 1.7), elbow_r=(-1, .4, -.5))


def call():
    """Down to the ground first, to draw them up out of it."""
    bent = READY.but(hips=(0, .06, -.16), hips_turn=(12, 0, 0), spine=(18, 0, 0), chest=(20, 0, 0), neck=(10, 0, 0), head=(-40, 0, 0), jaw=(12, 0, 0), hand_r=(-.36, -.5, .72), elbow_r=(-1, .3, .1), hand_l=(.42, -.36, 1.0))
    yield READY.to(bent, .6)
    yield bent
    yield bent.to(CALLING, .55)
    yield bent.to(CALLING, .9)
    yield CALLING.but(hand_r=(-.45, -.17, 1.74), hand_l=(.47, -.13, 1.47), chest=(-12, 0, 4), jaw=(36, 0, 0))


# The staff brought down at whoever is in front.
FELLED = READY.but(hips=(0, -.1, -.1), hips_turn=(8, 0, -6), spine=(14, 0, -5), chest=(18, -2, -10), neck=(4, 0, 4), head=(-38, 0, 10), jaw=(32, 0, 0), hand_l=(.28, -.54, 1.32), blade=(-.2, -.84, .42), elbow_l=(1, .3, -.4),
                   hand_r=(-.42, -.46, 1.3), elbow_r=(-1, .3, -.6), foot_r=(-.12, -.2, .1), foot_l=(.12, .16, .1))


def fell():
    low = FELLED.but(hand_l=(.2, -.54, 1.08), blade=(-.36, -.86, .06), chest=(22, -3, -14), jaw=(18, 0, 0), hand_r=(-.4, -.4, 1.12))
    yield FELLED
    yield FELLED.to(low, .7)
    yield low
    yield low.to(READY, .3).but(blade=(-.24, -.72, .5))
    yield low.to(READY, .65).but(blade=(-.05, -.35, .9))
    yield low.to(READY, .9)


def stagger():
    thrown = READY.but(hips=(-.04, .13, -.08), hips_turn=(-6, -4, 6), spine=(-9, -5, 6), chest=(-14, -8, 12), neck=(-4, 0, 0), head=(-12, -12, 8), jaw=(36, 0, 0), hand_l=(.52, -.08, 1.32), blade=(.42, .1, .9), elbow_l=(.6, .6, -.8),
                       hand_r=(-.6, -.14, 1.4), elbow_r=(-.5, .6, -.9), foot_l=(.14, .2, .1), foot_r=(-.13, -.02, .1))
    bowed = READY.but(hips=(.03, .08, -.17), hips_turn=(8, 3, 0), spine=(18, 4, 0), chest=(20, 6, 4), neck=(10, 0, 0), head=(-6, 8, -6), jaw=(16, 0, 0), hand_l=(.4, -.38, 1.1), blade=(-.08, -.08, 1), hand_r=(-.1, -.36, 1.12), elbow_r=(-1, .3, -.4))
    yield READY.to(thrown, .7).but(jaw=(22, 0, 0))
    yield thrown
    yield thrown.to(bowed, .65)
    yield bowed
    yield bowed.to(READY, .6)


BACK = .34      # how far off it falls, so that all of it is above the edge of the picture


def fall():
    """Onto its knees, and then over on its side, as dead as any of them."""
    def with_staff(p, at, up):
        p.loose = {"staff": staff_at(V(*at), up, V(0, 1, .25))}
        return p
    struck = READY.but(hips=(.02, .12, -.06), hips_turn=(-6, 2, 0), spine=(-10, 3, 0), chest=(-16, 4, 0), neck=(-6, 0, 0), head=(-14, 6, 0), jaw=(44, 0, 0), hand_l=(.56, -.06, 1.36), blade=(.32, .1, .94), elbow_l=(.6, .6, -.8), hand_r=(-.56, -.12, 1.42), elbow_r=(-.6, .6, -.8))
    kneeling = READY.but(hips=(.04, .26, -.47), hips_turn=(4, -4, 0), spine=(12, -6, 0), chest=(16, -8, 0), neck=(14, 0, 0), head=(4, -8, 0), jaw=(24, 0, 0), hand_l=(.42, .02, .66), hand_r=(-.3, -.06, .62), foot_l=(.13, .62, .1), foot_r=(-.12, .6, .1), toe_l=(60, 0, 0), toe_r=(60, 0, 0))
    down = READY.but(hips=(.16, BACK, -.80), hips_turn=(6, -84, 0), spine=(6, 0, 0), chest=(8, -3, 0), neck=(8, 6, 0), head=(-14, 10, 0), jaw=(20, 0, 0), hand_l=(-.16, -.02, .07), hand_r=(-.66, -.06, .06), elbow_l=(.4, -.5, .7), elbow_r=(-.3, -1, .1),
                     foot_l=(.86, BACK + .1, .2), foot_r=(.84, BACK - .06, .08), toe_l=(40, -80, 0), toe_r=(40, -80, 0), knee_l=(0, -1, .2), knee_r=(0, -1, 0))
    yield READY.to(struck, .8)
    yield struck
    yield with_staff(struck.to(kneeling, .6), (.5, .0, 1.02), (.5, -.1, .85))
    yield with_staff(kneeling, (.48, -.04, .60), (.85, -.12, .5))
    yield with_staff(kneeling.to(down, .4).but(hips_turn=(8, -34, 0), hips=(.08, .3, -.62)), (.38, -.08, .24), (1, -.14, .14))
    yield with_staff(down.but(hips=(.15, BACK, -.77), hips_turn=(6, -72, 0), head=(-10, -6, 0), hand_l=(-.1, -.02, .3)), (.3, -.12, .05), (1, -.12, .03))
    yield with_staff(down.but(jaw=(28, 0, 0), hand_l=(-.15, -.02, .12), head=(-12, 4, 0)), (.29, -.12, .05), (1, -.13, .02))
    yield with_staff(down, (.29, -.12, .045), (1, -.13, .02))


HEIGHT = [1] * 8        # It is still in its robes, which only lie on the floor.


def animate(scene, b, rig, parts, cloth, lit):
    end = studio.key_motions(scene, rig, bones(), [stand, walk, call, fell, stagger, fall])
    sink(scene, cloth, end - len(HEIGHT), HEIGHT, BACK)
    studio.go_dark(b.materials["Eye"], end)
    for _, ob in parts:
        if "ye" in ob.name:
            show(ob, [(1, True), (end - 3, False)])
    starts = {m.name: m.frame for m in scene.timeline_markers}
    for ob in lit:
        show(ob, [(1, False), (starts["Raise"] + 1, True), (starts["Swing"] + 3, False)])


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts, for a hem that comes forward


def build():
    scene = studio.new_scene("Gravecaller")
    b = studio.Builder(scene, make_materials())
    parts, cloth, lit = build_parts(b)
    rig = studio.build_rig(scene, "Gravecaller rig", bones(), parts)
    animate(scene, b, rig, parts, cloth, lit)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, SOLE)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
