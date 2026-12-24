"""Builds the lich in Blender: its bones, robes, staff, rig and animation.

    blender --background --python art/lich.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). Under its robes are bits of the skeleton warrior, and
its staff is where that has a sword. When it is slain the robes sink to the floor
with nobody in them.
"""
import math
import os
import sys

import bpy
import numpy as np
from mathutils import Matrix

# Blender does not look beside the script by itself.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
import skeleton
import studio
from skeleton import ELBOW, FIST, NAPE, SHOULDER, WRIST
from studio import SIDES, V, ellipsoid, loft, sided, surface, turned

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Violet": 0, "Bone": 0, "Gold": 30, "Teal": 40, "Brown": 60}


def make_materials():
    make = studio.material
    return {
        "Bone": make("Bone", (.36, .29, .18), (.66, .58, .42), (.07, .045, .025), .7),
        "Teeth": make("Teeth", (.6, .52, .36), (.8, .74, .58), (.12, .08, .04), .5),
        "Hollow": make("Hollow", (.012, .009, .007), (.02, .015, .011), (.004, .003, .003), 1),
        "Robe": make("Robe", (.034, .009, .052), (.125, .033, .18), (.012, .003, .018), .8, scale=8),
        "Mantle": make("Mantle", (.028, .007, .042), (.07, .018, .105), (.008, .002, .012), .75, scale=10),
        "Gold": make("Gold", (.36, .19, .02), (.72, .44, .07), (.08, .035, .004), .35, .35, 26),
        "Wood": make("Wood", (.07, .03, .012), (.19, .09, .035), (.02, .008, .003), .7, scale=22),
        "Eye": make("Eye", (.05, .75, .62), (.06, .85, .7), (.04, .6, .5), .3, glow=1.3),
        "Orb": make("Orb", (.03, .55, .47), (.07, .85, .72), (.03, .5, .4), .15, glow=.55),
        "Spark": make("Spark", (.06, .62, .5), (.1, .72, .58), (.06, .6, .5), .5, glow=.62),
    }


# The robes at rest -----------------------------------------------------------

def bones():
    return skeleton.bones("staff") + [("crown", "head", V(0, .02, 1.8), V(0, .02, 1.9))]


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}

# How wide, how deep and how far back the robe is at some heights, and how deep
# its folds are there.
CUT = [(1.53, .072, .07, .015, 0), (1.49, .12, .085, .018, 0), (1.44, .185, .115, .02, .01), (1.36, .19, .13, .015, .02), (1.2, .158, .122, .012, .03), (1.06, .142, .115, .01, .03),
       (.92, .175, .15, .01, .05), (.6, .225, .2, .015, .08), (.3, .262, .235, .02, .1), (.02, .30, .27, .03, .12)]


def robe_at(a, z, lift=0.0):
    """A point of the robe: a is the angle round from the front, to the viewer's right."""
    zs = [c[0] for c in CUT][::-1]
    wide, deep, back, fold = [np.interp(z, zs, [c[i] for c in CUT][::-1]) for i in range(1, 5)]
    k = 1 + fold * (math.sin(11 * a + 1.3 * math.sin(2 * a) + z) + .4 * math.sin(23 * a + 2 * z))
    return V((wide * k + lift) * math.sin(a), back - (deep * k + lift) * math.cos(a), z)


def smooth(x, a, b):
    t = np.clip((x - a) / (b - a), 0, 1)
    return t * t * (3 - 2 * t)


def weigh_robe(points):
    """The body moves the top of the robe, and the legs inside it the rest."""
    p = np.array(points)
    z, left = p[:, 2], smooth(p[:, 0], -.17, .17)
    chest, spine, legs, shins = smooth(z, 1.17, 1.32), smooth(z, 1.0, 1.14), 1 - smooth(z, .62, .97), 1 - smooth(z, .3, .62)
    out = {"chest": chest, "spine": spine * (1 - chest), "pelvis": (1 - spine) * (1 - legs)}
    for n, side in (("L", left), ("R", 1 - left)):
        out["thigh." + n], out["shin." + n] = legs * (1 - shins) * side, legs * shins * side
    return out


def build_parts(b):
    """Every mesh with what carries it, and those of them that are cloth."""
    parts, cloth, rng = [], [], np.random.default_rng(11)
    def part(bone, name, shapes, material="Bone", **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]
    def sew(name, shapes, material, weigh=weigh_robe):
        ob = part(None, name, shapes, material)
        parts[-1] = (weigh([v.co for v in ob.data.vertices]), ob)
        cloth.append(ob)

    skeleton.add_skull(part)
    skeleton.add_neck(part)
    for n, s in SIDES:
        E, W = sided(ELBOW, s), sided(WRIST, s)
        o = V(s * .0145, 0, 0)
        part("forearm." + n, "Forearm." + n, [skeleton.shaft(E + V(0, .008, .008) - o, W - o * .9, .0105, .021, .015, -o * .5), skeleton.shaft(E + o * .8, W + o * .9, .0115, .017, .019, o * .7)])
        part("hand." + n, "Hand." + n, skeleton.hand(W, s, grip=n == "L"))
        # A light, deep in each socket.
        part("head", "Eye." + n, [ellipsoid(sided(V(.0405, -.084, 1.692), s), (.0115, .011, .0115))], "Eye")

    # The robe, from its neck to a hem in tatters.
    n = 88
    round_ = [math.pi * (2 * k / n - 1) for k in range(n + 1)]        # with its seam at the back
    hem = [max(.02, .05 + .05 * math.sin(5 * a + 1) + rng.uniform(-.05, .05)) for a in round_[:-1]]
    hem.append(hem[0])
    sew("Robe", [surface([[robe_at(a, 1.53 + (hem[k] - 1.53) * t) for k, a in enumerate(round_)] for t in np.linspace(0, 1, 46)])], "Robe")
    # Gold down the front from its belt, with a darker panel between.
    sew("Panel", [surface([[robe_at(a, z, .006) for a in np.linspace(-.3, .3, 9)] for z in np.linspace(1.05, .09, 30)])], "Mantle")
    for _, s in SIDES:
        sew("Trim", [surface([[robe_at(s * a, z, .010) for a in np.linspace(.27, .36, 4)] for z in np.linspace(1.05, .075, 30)])], "Gold")
    sew("Belt", [surface([[robe_at(a, z, .012 + .006 * math.sin((z - 1.03) * 62)) for a in round_] for z in np.linspace(1.03, 1.08, 6)]), ellipsoid(V(0, -.125, 1.055), (.034, .016, .034))], "Gold")

    # A mantle over its shoulders, edged with gold, and a tall collar behind.
    def mantle(a, t, lift=0.0):
        point = .05 * abs(math.sin(4 * a))
        z = 1.525 - (.2 + point) * t ** 1.35
        return V((.085 + .2 * t ** .7 + lift) * math.sin(a), .02 - (.08 + .115 * t ** .75 + lift) * math.cos(a), z)
    def weigh_mantle(points):
        p = np.array(points)
        out = {"chest": np.ones(len(p))}
        for n, s in SIDES:
            out["upperarm." + n] = .5 * smooth(p[:, 0] * s, .13, .27)
            out["chest"] = out["chest"] - out["upperarm." + n]
        return out
    sew("Mantle", [surface([[mantle(a, t) for a in round_] for t in np.linspace(0, 1, 14)])], "Mantle", weigh_mantle)
    sew("Mantle edge", [surface([[mantle(a, t, .005) for a in round_] for t in np.linspace(.9, 1.02, 4)])], "Gold", weigh_mantle)
    def collar(u, t, lift=0.0):
        a = math.pi + u * 2.15
        tall = .29 * (1 - .55 * abs(u) ** 2.2)
        out = .088 + .105 * t ** 1.3 + lift
        return V(out * 1.1 * math.sin(a), .03 - out * math.cos(a), 1.5 + tall * t)
    us = np.linspace(-1, 1, 41)
    chest = lambda points: {"chest": np.ones(len(points))}
    sew("Collar", [surface([[collar(u, t) for u in us] for t in np.linspace(0, 1, 10)])], "Robe", chest)
    sew("Collar edge", [loft([collar(u, 1) for u in us], [.0085] * 41, 8, up=V(0, 0, 1))], "Gold", chest)
    sew("Chain", [loft([V(.115 * math.sin(a), -.075 - .085 * math.cos(a) * .9, 1.41 - .075 * math.cos(a)) for a in np.linspace(-1.5, 1.5, 15)], [.0085] * 15, 8, up=V(0, -1, 0)), ellipsoid(V(0, -.166, 1.315), (.034, .013, .038))], "Gold", chest)
    sew("Amulet", [ellipsoid(V(0, -.178, 1.315), (.018, .01, .021))], "Orb", chest)

    # Sleeves, wide at the wrist and in rags. The arm in them is only bone.
    for n, s in SIDES:
        S, E, W = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST)]
        length = [(S - E).length, (E - W).length]
        def along(t):
            return S.lerp(E, t) if t < 1 else E.lerp(W, t - 1)
        turns = [math.pi * (2 * k / 36 - 1) for k in range(37)]
        ragged = [rng.uniform(-.1, .1) + (.16 if math.cos(a) < 0 else 0) for a in turns[:-1]]
        ragged.append(ragged[0])
        rows = []
        for t in np.linspace(-.2, 1.72, 26):
            wide = np.interp(t, [-.2, -.12, 0, .5, 1, 1.35, 1.72], [.015, .055, .078, .07, .072, .092, .125])
            row = []
            for k, a in enumerate(turns):
                fold = 1 + .06 * math.sin(5 * a + 3 * t) * smooth(t, .2, 1.2)
                q = along(t + ragged[k] * float(smooth(t, 1.2, 1.72)))
                row.append(q + V(wide * fold * math.sin(a), -wide * 1.12 * fold * math.cos(a), 0))
            rows.append(row)
        def weigh_sleeve(points):
            z = np.array(points)[:, 2]
            upper, body = smooth(z, E.z - .07, E.z + .07), .35 * smooth(z, S.z - .06, S.z + .05)
            return {"forearm." + n: 1 - upper, "upperarm." + n: upper * (1 - body), "chest": upper * body}
        sew("Sleeve." + n, [surface(rows)], "Robe", weigh_sleeve)
        cuff = [[p + V(math.sin(a), -math.cos(a), 0) * .005 for a, p in zip(turns, row)] for row in rows[-3:]]
        sew("Cuff." + n, [surface(cuff)], "Gold", weigh_sleeve)

    # A crown, on a head that has shrunk since it was made.
    ring = lambda a, z, out: V((.115 + out) * math.sin(a), .024 - (.135 + out) * math.cos(a), z + .012 * math.cos(a))
    band = [surface([[ring(a, 1.792 + dz, out) for a in round_] for dz, out in [(0, -.004), (0, .006), (.034, .009), (.034, -.002), (0, -.004)]])]
    for k in range(9):
        a = 2 * math.pi * k / 9
        tall = .085 if k % 3 == 0 else .062
        band.append(loft([ring(a, 1.82, .003), ring(a, 1.82 + tall * .55, .009), ring(a, 1.82 + tall, .016)], [(.021, .006), (.012, .006), (.002, .002)], 8, up=V(math.sin(a), -math.cos(a), 0)))
        band.append(ellipsoid(ring(a, 1.823 + tall, .016), (.0085,) * 3, rings=6, segments=8))
    part("crown", "Crown", band, "Gold")
    part("crown", "Gem", [ellipsoid(ring(0, 1.812, .012), (.014, .008, .016))], "Orb")

    # The staff, made along its bone: -Y is up.
    up = lambda d, x=0.0, z=0.0: FIST + V(x, -d, z)
    knots = np.linspace(-1.1, .52, 28)
    part("staff", "Staff", [loft([up(d, .007 * math.sin(9 * d), .006 * math.cos(7 * d)) for d in knots], [.0165 + .003 * math.sin(31 * d) + .005 * float(smooth(d, .3, .5)) for d in knots], 10, up=V(0, 0, 1))]
         + [loft([up(.48, x * .012, z * .012), up(.545, x * .05, z * .05), up(.61, x * .06, z * .06), up(.665, x * .028, z * .028)], [.014, .012, .0095, .003], 8, up=V(.3, 0, 1)) for x, z in ((1, 0), (-1, 0), (0, 1), (0, -1))], "Wood")
    part("staff", "Ferrule", [loft([up(.43), up(.47)], [.026, .029]), loft([up(-1.1), up(-1.04)], [.02, .021])], "Gold")
    part("staff", "Orb", [ellipsoid(ORB, (.05,) * 3)], "Orb")
    rays = [ellipsoid(ORB, (.066,) * 3)]
    for k in range(16):
        way = V(*rng.normal(size=3)).normalized()
        rays.append(loft([ORB + way * .04, ORB + way * rng.uniform(.13, .23)], [.017, .001], 6))
    part("staff", "Spark", rays, "Spark")
    return parts, cloth


ORB = FIST + V(0, -.605, 0)


# Rig -------------------------------------------------------------------------

class Pose(studio.Armed):
    """loose has bones that have come away, by where they are now."""
    rest, held = REST, "staff"
    start = dict(
        hips=(0, 0, -.02), hips_turn=(0, 0, 0), spine=(3, 0, 0), chest=(5, 0, 0), neck=(4, 0, 0), head=(-4, 0, 0), jaw=(3, 0, 0),
        hand_l=(.43, -.24, 1.17), hand_r=(-.36, -.24, 1.02), blade=(.03, -.05, 1), flat=(0, 0, 0), elbow_l=(.7, .8, -.5), elbow_r=(-.7, .8, -.4),
        foot_l=(.11, .03, .1), foot_r=(-.11, -.03, .1), toe_l=(0, 0, 10), toe_r=(0, 0, -10), knee_l=(.1, -1, 0), knee_r=(-.1, -1, 0))
    loose = {}

    def matrices(self):
        m = super().matrices()
        m["crown"] = m["head"]
        m.update(self.loose)
        return m


# Motion ----------------------------------------------------------------------

READY = Pose()


def stand():
    """Still, as it has all the time in the world."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.005 * c, 0, -.02 + .004 * a), chest=(5 - 1.5 * a, 0, 0), head=(-4 + 2 * a, -2 * c, 4 * c), jaw=(4 + 4 * max(0, a), 0, 0), hand_r=(-.36 + .008 * c, -.26, 1.02 + .02 * a))


def walk():
    """A stately glide, with the staff put down at every other step."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def foot(phase, x):
            y, lift = -.17 * math.cos(phase), max(0, -math.sin(phase))
            return (x, y, .1 + .07 * lift), (14 * lift * math.cos(phase), 0, 8 if x > 0 else -8)
        (fl, tl), (fr, tr) = foot(a, .1), foot(a + math.pi, -.1)
        c, s = math.cos(a), math.sin(a)
        planted = max(0, -s)
        yield READY.but(hips=(.012 * s, 0, -.03 - .009 * math.cos(2 * a)), hips_turn=(2, 1.5 * s, 5 * c), spine=(4, 0, -2 * c), chest=(6, -1.5 * s, -4 * c), head=(-7, 1.5 * s, 2 * c), foot_l=fl, foot_r=fr, toe_l=tl, toe_r=tr,
                        hand_l=(.43 + .01 * s, -.28 - .07 * c, 1.17 + .06 * planted), blade=(.03 + .03 * s, -.05 - .1 * c, 1), hand_r=(-.36, -.28 + .05 * c, 1.04 + .02 * s), jaw=(4, 0, 0))


# With its staff on high, calling down whatever answers it.
CALLING = READY.but(hips=(0, .05, -.02), hips_turn=(-3, 0, 4), spine=(-5, 0, 3), chest=(-8, 2, 5), neck=(0, 0, 0), head=(-2, -3, -8), jaw=(24, 0, 0), hand_l=(.4, -.14, 1.6), blade=(.1, .06, 1), elbow_l=(1, .4, -.4),
                    hand_r=(-.52, -.2, 1.5), elbow_r=(-1, .5, -.7))


def call():
    gather = READY.but(hips=(0, .03, -.05), hand_l=(.45, -.2, 1.3), blade=(.12, 0, 1), hand_r=(-.42, -.34, 1.14), chest=(3, 0, 3), head=(-6, 0, -4), jaw=(12, 0, 0))
    yield READY.to(gather, .7)
    yield gather.to(CALLING, .4)
    yield gather.to(CALLING, .9)
    yield CALLING
    yield CALLING.but(hand_l=(.4, -.1, 1.62), blade=(.13, .14, 1), hand_r=(-.54, -.16, 1.55), jaw=(30, 0, 0), chest=(-11, 2, 6))


# The staff brought down at the viewer, and the other hand after it.
LOOSED = READY.but(hips=(0, -.1, -.07), hips_turn=(5, 0, -6), spine=(9, 0, -5), chest=(12, -2, -10), neck=(0, 0, 4), head=(-20, 0, 10), jaw=(32, 0, 0), hand_l=(.3, -.52, 1.36), blade=(-.24, -.8, .42), elbow_l=(1, .3, -.4),
                   hand_r=(-.44, -.5, 1.38), elbow_r=(-1, .3, -.6), foot_r=(-.12, -.2, .1), foot_l=(.12, .16, .1))


def loose():
    low = LOOSED.but(hand_l=(.24, -.5, 1.12), blade=(-.4, -.8, .1), chest=(15, -3, -14), jaw=(20, 0, 0), hand_r=(-.42, -.42, 1.2))
    yield LOOSED
    yield LOOSED.to(low, .7)
    yield low
    yield low.to(READY, .3).but(blade=(-.25, -.7, .5))
    yield low.to(READY, .65).but(blade=(-.05, -.35, .9))
    yield low.to(READY, .9)


def stagger():
    thrown = READY.but(hips=(-.04, .12, -.06), hips_turn=(-6, -4, 6), spine=(-9, -5, 6), chest=(-13, -8, 12), neck=(-4, 0, 0), head=(-14, -12, 8), jaw=(36, 0, 0), hand_l=(.52, -.06, 1.34), blade=(.42, .12, .9), elbow_l=(.6, .6, -.8),
                       hand_r=(-.6, -.14, 1.4), elbow_r=(-.5, .6, -.9), foot_l=(.14, .2, .1), foot_r=(-.13, -.02, .1))
    bowed = READY.but(hips=(.03, .08, -.13), hips_turn=(8, 3, 0), spine=(15, 4, 0), chest=(17, 6, 4), neck=(6, 0, 0), head=(4, 8, -6), jaw=(16, 0, 0), hand_l=(.42, -.34, 1.12), blade=(-.1, -.08, 1), hand_r=(-.12, -.3, 1.18), elbow_r=(-1, .3, -.4))
    yield READY.to(thrown, .7).but(jaw=(22, 0, 0))
    yield thrown
    yield thrown.to(bowed, .65)
    yield bowed
    yield bowed.to(READY, .6)


BACK = .32      # how far off its robes sink, so that all of the heap is above the edge of the picture


def set_down(bone, pivot, at, turn):
    """A bone with a point of it put somewhere, and turned some degrees."""
    return Matrix.Translation(at) @ turned(turn) @ Matrix.Translation(-pivot)


def fall():
    """Whatever kept it standing goes, and its robes sink to the floor."""
    def sunk(p, z, y):
        """All of it, feet too, down through the floor; see 'sink'."""
        return p.but(hips=(p.at["hips"].x, y, -z), foot_l=(.12, y + .03, .1 - z), foot_r=(-.12, y - .03, .1 - z))
    def staff(at, up):
        """The staff with the middle of its grip somewhere, pointing some way."""
        return Matrix.Translation(at) @ studio.frame_of(V(*up), V(0, -.3, 1)).to_4x4() @ studio.frame_of(V(0, -1, 0), V(0, 0, 1)).transposed().to_4x4() @ Matrix.Translation(-FIST)
    struck = READY.but(hips=(0, .1, -.03), hips_turn=(-5, 2, 0), spine=(-8, 3, 0), chest=(-14, 4, 0), head=(-22, 6, 0), jaw=(44, 0, 0), hand_l=(.56, -.04, 1.46), blade=(.3, .1, .95), elbow_l=(.6, .6, -.8), hand_r=(-.6, -.1, 1.52), elbow_r=(-.6, .6, -.8))
    yield READY.to(struck, .8)
    yield sunk(struck, .16, .16).but(hand_l=(.54, -.02, 1.38), hand_r=(-.56, .0, 1.5), jaw=(48, 0, 0))
    p = sunk(struck, .46, .24).but(hand_l=(.5, .1, .98), hand_r=(-.52, .12, 1.12), chest=(-4, 6, 0), head=(-10, 10, 0))
    p.loose = {"staff": staff(V(.54, .06, .98), (.35, -.1, .92))}
    yield p
    p = sunk(struck, .74, BACK).but(hand_l=(.52, .2, .55), hand_r=(-.54, .2, .62), chest=(6, 8, 0), head=(-4, 14, 0), jaw=(36, 0, 0))
    p.loose = {"staff": staff(V(.62, .02, .62), (.8, -.1, .55))}
    yield p
    def heap(deep, head, tilt, crown, lean, jaw, arms):
        p = sunk(READY, deep, BACK).but(hand_l=(.6, .1, arms), hand_r=(-.61, .08, arms), chest=(10, 8, 0), jaw=(jaw, 0, 0), elbow_l=(.4, 1, .1), elbow_r=(-.4, 1, .1))
        skull = set_down("head", NAPE, head, tilt)
        p.loose = {"staff": staff(V(.3, -.12, .05), (1, -.12, .03)), "head": skull, "jaw": skull @ studio.about(REST["jaw"][1], turned((jaw, 0, 0))), "crown": set_down("crown", V(0, .024, 1.79), crown, lean) if crown else skull,
                   "neck": set_down("neck", NAPE, V(0, BACK, .05), (80, 0, 0))}
        return p
    p = heap(.98, V(-.02, .12, .52), (4, 18, 6), None, None, 30, .28)
    p.loose["staff"] = staff(V(.5, -.05, .3), (.97, -.12, .22))
    yield p
    yield heap(1.14, V(-.04, .0, .3), (14, -24, 0), V(.14, -.04, .46), (10, 44, 0), 24, .11)
    yield heap(1.22, V(-.03, -.1, .2), (6, -48, -6), V(.3, -.18, .16), (30, 74, 10), 14, .07)
    yield heap(1.24, V(-.02, -.11, .18), (4, -58, -8), V(.37, -.18, .125), (24, 98, 14), 10, .06)


# How much is left of the height of the robes, for each frame of the fall.
HEIGHT = [1, 1, 1, .95, .9, .85, .8, .75]


def sink(scene, cloth, first):
    """Give the robes a floor to lie on. For each frame of the fall there are
    copies of them as they are posed, with what is below the floor spread over it."""
    for k, height in enumerate(HEIGHT):
        scene.frame_set(first + k)
        graph = bpy.context.evaluated_depsgraph_get()
        for ob in cloth:
            me = bpy.data.meshes.new_from_object(ob.evaluated_get(graph))
            p = np.array([v.co for v in me.vertices])
            top = p[:, 2] * height
            deep = np.maximum(0, .03 - top)
            out = p[:, :2] - (0, BACK if k > 2 else .2)
            far = np.linalg.norm(out, axis=1) + 1e-6
            way = np.arctan2(out[:, 0], out[:, 1])
            spread = deep * .42 * (1 + .25 * np.sin(5 * way + 1)) + .10 * (1 - height)
            p[:, :2] += out / far[:, None] * spread[:, None] * (1, .75)
            # What lies on the floor is in folds.
            fold = .5 + .5 * np.sin(13 * way + 9 * far + 2 * np.sin(3 * way))
            p[:, 2] = np.where(deep > 0, .012 + fold * .055 * np.minimum(1, deep / .2) + (p[:, 2] - p[:, 2].min()) * .02, top + (1 - height) * .05 * fold)
            me.vertices.foreach_set("co", p.ravel())
            sunk = bpy.data.objects.new(f"Sunk {ob.name} {k}", me)
            scene.collection.objects.link(sunk)
            show(sunk, [(1, False), (first + k, True), (first + k + 1, False)])
    for ob in cloth:
        show(ob, [(1, True), (first, False)])


def show(ob, when):
    for f, shown in when:
        ob.hide_render = ob.hide_viewport = not shown
        ob.keyframe_insert("hide_render", frame=f)
        ob.keyframe_insert("hide_viewport", frame=f)


def animate(scene, b, rig, parts, cloth):
    end = studio.key_motions(scene, rig, bones(), [stand, walk, call, loose, stagger, fall])
    sink(scene, cloth, end - len(HEIGHT))
    for bone, ob in parts:
        if ob.name.startswith("Eye"):
            show(ob, [(1, True), (end - 3, False)])
    studio.go_dark(b.materials["Eye"], end)
    studio.go_dark(b.materials["Orb"], end)
    # The orb blazes as it gathers power, and as it is let go.
    starts = {m.name: m.frame for m in scene.timeline_markers}
    spark = next(ob for _, ob in parts if ob.name.startswith("Spark"))
    show(spark, [(1, False), (starts["Raise"] + 2, True), (starts["Swing"] + 3, False)])


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts, for a hem that comes forward


def build():
    scene = studio.new_scene("Lich")
    b = studio.Builder(scene, make_materials())
    parts, cloth = build_parts(b)
    rig = studio.build_rig(scene, "Lich rig", bones(), parts)
    animate(scene, b, rig, parts, cloth)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, SOLE)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
