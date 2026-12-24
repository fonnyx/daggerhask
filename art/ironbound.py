"""Builds the ironbound in Blender: its armour, sword, rig and animation.

    blender --background --python art/ironbound.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). It is made on the bones of a man, which nobody sees as
there is nobody in it, and the game shows it larger than that.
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
from robes import show
from skeleton import ANKLE, ELBOW, FIST, HIP, KNEE, NAPE, SHOULDER, WRIST
from studio import SIDES, V, box, ellipsoid, loft, sided, surface

# Ramps for its colours, and what each costs; see sheet.py. The game lights up
# whatever is violet when the ironbound has drunk a spell, so only its runes may be.
RAMPS = {"Grey": 0, "Violet": 60, "Fire": 60, "Brown": 60}


def make_materials():
    make = studio.material
    return {
        "Steel": make("Steel", (.10, .10, .105), (.27, .27, .28), (.03, .027, .025), .4, .5, 9),
        "Edge": make("Edge", (.26, .26, .27), (.42, .42, .43), (.06, .055, .05), .35, .5, 20),
        "Blade": make("Blade", (.27, .27, .28), (.50, .50, .51), (.10, .09, .08), .35, .55, 22),
        "Mail": make("Mail", (.018, .018, .019), (.05, .05, .052), (.006, .006, .006), .7, .3, 60),
        "Leather": make("Leather", (.05, .024, .01), (.14, .07, .03), (.014, .007, .003), .75),
        "Hollow": make("Hollow", (.006, .006, .006), (.01, .01, .01), (.002, .002, .002), 1),
        "Rune": make("Rune", (.11, .02, .20), (.15, .03, .27), (.10, .02, .18), .6, glow=.55),
        "Fire": make("Fire", (.9, .25, .02), (1, .42, .05), (.9, .25, .02), .5, glow=1.5),
        "Heart": make("Heart", (1, .75, .25), (1, .85, .4), (1, .75, .25), .5, glow=2.2),
    }


# The armour at rest ----------------------------------------------------------

CHIN = V(0, -.11, 1.572)        # where its visor is hinged


def bones():
    """A skeleton's, but with a visor for a jaw."""
    return [(name, parent, CHIN, CHIN + V(0, 0, .2)) if name == "jaw" else (name, parent, head, tail) for name, parent, head, tail in skeleton.bones()]


REST = {name: (parent, head, tail) for name, parent, head, tail in bones()}


def turning(heights, wide, deep, y=0.0, keel=0.0):
    """A plate that goes round a body, as a function of the way round (0 is the
    front), the height, and how far off it."""
    def at(a, z, lift=0.0):
        w, d = np.interp(z, heights, wide) + lift, np.interp(z, heights, deep) + lift
        return V(w * math.sin(a), y - d * math.cos(a) - keel * max(0, math.cos(a)) ** 10, z)
    return at


helm = turning([1.555, 1.62, 1.70, 1.78, 1.83, 1.865, 1.885], [.098, .112, .119, .117, .098, .062, .002], [.112, .126, .134, .130, .108, .068, .002], .015, .016)
breast = turning([1.15, 1.22, 1.32, 1.41, 1.47, 1.52, 1.545], [.152, .172, .212, .222, .190, .125, .10], [.120, .140, .172, .176, .148, .105, .09], .03, .022)
fauld = turning([.87, 1.0, 1.10], [.222, .195, .160], [.180, .160, .130], .02, .012)

ROUND = [math.pi * (2 * k / 64 - 1) for k in range(65)]


def band(plate, z0, z1, lift=0.0, ways=ROUND, rows=8):
    return surface([[plate(a, z, lift) for a in ways] for z in np.linspace(z0, z1, rows)])


def rim(plate, z, lift, r, ways=ROUND):
    return loft([plate(a, z, lift) for a in ways], [r] * len(ways), 8, up=V(0, 0, 1))


def cut_into(plate, strokes, r):
    """Lines on the front of a plate, each between two places across and up."""
    out = []
    for (x0, z0), (x1, z1) in strokes:
        path = []
        for t in np.linspace(0, 1, 9):
            x, z = x0 + (x1 - x0) * t, z0 + (z1 - z0) * t
            wide = plate(math.pi / 2, z).x
            path.append(plate(math.asin(max(-1, min(1, x / wide))), z, .003))
        out.append(loft(path, [r] * 9, 8, up=V(0, -1, 0)))
    return out


def add_sword(part):
    """Made along its bone: -Y is up the blade, and X is across it."""
    ys = [(.07, .036), (.6, .032), (.88, .027), (.99, .016), (1.05, .0005)]
    blade, faces, rows = [], [], 40
    for i in range(rows + 1):
        d = ys[0][0] + (ys[-1][0] - ys[0][0]) * i / rows
        w = float(np.interp(d, [y for y, _ in ys], [w for _, w in ys]))
        nicks = [w * (.84 if i in (12, 25) else 1), w * (.82 if i in (18, 31, 32) else 1)]
        for x, z in [(-nicks[0], 0), (-.006, .0075), (.006, .0075), (nicks[1], 0), (.006, -.0075), (-.006, -.0075)]:
            blade.append(FIST + V(x if w > .006 else x * w / .006, -d, z * min(1, w / .016)))
    for i in range(rows):
        faces += [(i * 6 + k, i * 6 + (k + 1) % 6, i * 6 + 6 + (k + 1) % 6, i * 6 + 6 + k) for k in range(6)]
    part("sword", "Blade", [(blade, faces + [(5, 4, 3, 2, 1, 0)])], "Blade")
    part("sword", "Hilt", [loft([FIST + V(x, -.062 - .02 * abs(x / .15) ** 2, 0) for x in (-.15, -.135, -.06, 0, .06, .135, .15)], [.010, .017, .013, .018, .013, .017, .010], up=V(0, 0, 1)),
                           ellipsoid(FIST + V(0, .112, 0), (.028, .024, .024))], "Edge")
    part("sword", "Grip", [loft([FIST + V(0, .1 - .155 * i / 12, 0) for i in range(13)], [.0165 if i % 2 else .019 for i in range(13)], up=V(0, 0, 1))], "Leather")


def build_parts(b):
    """Every mesh, with the bone that carries it."""
    parts = []
    def part(bone, name, shapes, material="Steel", **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]

    # The helm, open in front, and dark inside but for a fire.
    behind = [a for a in np.linspace(.98, 2 * math.pi - .98, 49)]
    part("head", "Helm", [band(helm, 1.555, 1.80, 0, behind, 14), band(helm, 1.795, 1.885, 0, ROUND, 12)])
    part("head", "Helm edges", [rim(helm, 1.795, .003, .0085), rim(helm, 1.56, .002, .010, behind), loft([helm(0, z, .006) for z in np.linspace(1.80, 1.87, 6)] + [V(0, .015, 1.893)] + [helm(math.pi, z, .006) for z in np.linspace(1.87, 1.60, 12)], [(.0075, .013)] * 19, 8, up=V(1, 0, 0))]
         + [loft([helm(s * .98, z, .001) for z in np.linspace(1.56, 1.795, 8)], [.0085] * 8, 8, up=V(0, 1, 0)) for s in (1, -1)], "Edge")
    part("head", "Void", [ellipsoid(V(0, .008, 1.69), (.108, .108, .155))], "Hollow")
    part("head", "Fire", [ellipsoid(V(0, -.07, 1.675), (.058, .050, .082)), *[loft([V(x, -.09, 1.70), V(x * 1.3, -.10, 1.74), V(x * .9, -.085, z)], [.024, .017, .002], 8) for x, z in ((-.028, 1.785), (.004, 1.80), (.032, 1.775))]], "Fire")
    part("head", "Heart of the fire", [ellipsoid(V(0, -.108, 1.665), (.030, .022, .044))], "Heart")
    # The visor, with a slit to look out of that nobody does.
    front = list(np.linspace(-1.02, 1.02, 33))
    visor = lambda a, z, lift=0.0: helm(a, z, .010 + lift)
    part("jaw", "Visor", [band(visor, 1.565, 1.80, 0, front, 14)])
    part("jaw", "Visor edges", [rim(visor, 1.80, .001, .008, front), rim(visor, 1.565, .001, .009, front), loft([visor(0, z, .004) for z in np.linspace(1.57, 1.80, 9)], [(.009, .010)] * 9, 8, up=V(1, 0, 0)),
                                rim(visor, 1.732, .002, .0055, front), rim(visor, 1.685, .002, .0055, front)], "Edge")
    slits = [band(visor, 1.690, 1.727, .0035, list(np.linspace(s * .13, s * .86, 9)), 3) for s in (1, -1)]
    breaths = [ellipsoid(visor(s * a, z, .001), (.0065, .006, .0085), rings=6, segments=8) for s in (1, -1) for a in (.26, .46, .66) for z in (1.605, 1.645)]
    part("jaw", "Slit", slits + breaths, "Hollow")
    part("neck", "Gorget", [loft([V(0, .02, z) for z in (1.47, 1.505, 1.54, 1.572)], [(.150, .125), (.122, .112), (.104, .102), (.108, .108)], 32, up=V(0, 1, 0))])
    part("neck", "Gorget edge", [loft([V(.110 * math.sin(a), .02 - .110 * math.cos(a), 1.572) for a in ROUND], [.008] * 65, 8, up=V(0, 0, 1))], "Edge")

    # The body.
    part("spine", "Belly", [loft([V(0, .03, z) for z in (1.02, 1.1, 1.18, 1.26)], [(.148, .118), (.142, .112), (.150, .118), (.150, .118)], 28, up=V(0, 1, 0))], "Mail")
    part("chest", "Cuirass", [band(breast, 1.15, 1.545, 0, ROUND, 22)])
    part("chest", "Cuirass edges", [rim(breast, 1.155, .002, .011), rim(breast, 1.205, .002, .0065), rim(breast, 1.525, .003, .0085)], "Edge")
    part("chest", "Rivets", [ellipsoid(breast(a, 1.18, .003), (.0085,) * 3, rings=6, segments=8) for a in np.linspace(-1.35, 1.35, 10)], "Edge")
    m, h, w = 1.35, .092, .092
    part("chest", "Runes", cut_into(breast, [((0, 1.475), (0, 1.225))] + [((sx * w, m), (0, m + sz * h)) for sx in (1, -1) for sz in (1, -1)], .0105), "Rune")
    part("pelvis", "Belt", [band(fauld, 1.045, 1.095, .008), rim(fauld, 1.045, .008, .007), rim(fauld, 1.095, .008, .007)], "Leather")
    part("pelvis", "Buckle", [box(fauld(0, 1.07, .014), (.030, .008, .030))], "Edge")
    part("pelvis", "Mail skirt", [band(fauld, .84, 1.06, -.012)], "Mail")
    for k, (z0, z1) in enumerate([(.985, 1.05), (.935, .995), (.885, .945)]):
        part("pelvis", f"Fauld {k}", [band(fauld, z0, z1, .010 - .003 * k)])
        part("pelvis", f"Fauld edge {k}", [rim(fauld, z0, .010 - .003 * k, .0065)], "Edge")

    for n, s in SIDES:
        S, E, W, H, K, A = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST, HIP, KNEE, ANKLE)]
        limb = lambda a, b, ts, rs: loft([a.lerp(b, t) for t in ts], rs, 20)
        # Arms, with three plates over each shoulder.
        part("upperarm." + n, "Sleeve." + n, [limb(S, E, (-.05, .5, 1), (.062, .056, .050))], "Mail")
        part("upperarm." + n, "Elbow joint." + n, [ellipsoid(E, (.052,) * 3)], "Mail")
        part("upperarm." + n, "Rerebrace." + n, [limb(S, E, (.35, .5, .8), (.066, .066, .060))])
        cap, edges = [], []
        for k, (dz, r) in enumerate([(0, 1), (-.062, .93), (-.115, .84)]):
            c, size = S + V(s * (.028 + .010 * k), 0, .012 + dz), (.118 * r, .122 * r, .098 * r)
            dome = lambda a, u: c + V(size[0] * math.sin(a) * math.sin(u), -size[1] * math.cos(a) * math.sin(u), size[2] * math.cos(u))
            cap.append(surface([[dome(a, u) for a in ROUND] for u in np.linspace(.02 if k == 0 else .7, 1.62, 12)]))
            edges.append(loft([dome(a, 1.62) for a in ROUND], [.0085] * 65, 8, up=V(0, 0, 1)))
            if k == 0:
                stroke = [dome(s * .25, u) + V(0, -.004, .002) for u in np.linspace(.62, 1.5, 9)]
                part("upperarm." + n, "Shoulder rune." + n, [loft(stroke, [.0105] * 9, 8, up=V(1, 0, 0))], "Rune")
        part("upperarm." + n, "Pauldron." + n, cap)
        part("upperarm." + n, "Pauldron edges." + n, edges, "Edge")
        part("forearm." + n, "Couter." + n, [ellipsoid(E + V(s * .008, .004, 0), (.066, .068, .060)), loft([E + V(s * .05, .01, 0), E + V(s * .085, .035, .01)], [.03, .003])])
        part("forearm." + n, "Vambrace." + n, [limb(E, W, (.14, .4, .75, .84, 1.02), (.060, .060, .050, .056, .074))])
        part("forearm." + n, "Vambrace edge." + n, [limb(E, W, (.99, 1.05), (.077, .079))], "Edge")
        part("forearm." + n, "Cuff." + n, [limb(E, W, (.9, 1.05), (.055, .04))], "Mail")
        grip, about = n == "L", sided(FIST, s) if n == "L" else W
        ob = part("hand." + n, "Gauntlet." + n, skeleton.hand(W, s, grip=grip) + [ellipsoid(W + V(s * (.022 if grip else .006), -.004, -.05), (.018, .036, .044)), ellipsoid(W, (.034, .034, .03))])
        for v in ob.data.vertices:
            v.co = about + (v.co - about) * (1.32 if grip else 1.4)

        # Legs, each with a plate of the skirt.
        part("thigh." + n, "Hose." + n, [limb(H, K, (-.05, .5, 1), (.088, .076, .062))], "Mail")
        part("thigh." + n, "Knee joint." + n, [ellipsoid(K, (.062,) * 3)], "Mail")
        part("thigh." + n, "Cuisse." + n, [limb(H, K, (.12, .4, .7, .92), (.094, .092, .080, .070))])
        tasset = lambda a, t: H + V(s * .012 + (.108 + .014 * t) * math.sin(a), .0 - (.112 + .014 * t) * math.cos(a), .02 - .25 * t + .03 * t * abs(math.sin(a)))
        ways = [s * .1 + a for a in np.linspace(-1.05, 1.2 if s > 0 else 1.05, 17)]
        part("thigh." + n, "Tasset." + n, [surface([[tasset(a, t) for a in ways] for t in np.linspace(0, 1, 8)])])
        part("thigh." + n, "Tasset edge." + n, [loft([tasset(a, 1) for a in ways], [.0085] * 17, 8, up=V(0, 0, 1)), loft([tasset(a, .52) for a in ways], [.006] * 17, 8, up=V(0, 0, 1))], "Edge")
        part("shin." + n, "Poleyn." + n, [ellipsoid(K + V(0, -.012, .004), (.074, .078, .070)), loft([K + V(0, -.07, .004), K + V(0, -.108, .012)], [.032, .003])])
        part("shin." + n, "Poleyn edge." + n, [loft([K + V(.077 * math.sin(a), -.012 - .081 * math.cos(a), .004) for a in ROUND], [.0065] * 65, 8, up=V(0, 0, 1))], "Edge")
        part("shin." + n, "Greave." + n, [limb(K, A, (.13, .35, .7, .95, 1.04), (.066, .076, .060, .058, .068))])
        part("shin." + n, "Greave ridge." + n, [loft([K.lerp(A, t) + V(0, -r - .001, 0) for t, r in ((.15, .066), (.35, .076), (.7, .060), (.98, .060))], [(.007, .009)] * 4, 8, up=V(0, 1, 0))], "Edge")
        toe = V(s * .012, 0, 0)
        part("foot." + n, "Sabaton." + n, [ellipsoid(A + V(0, .016, -.05), (.056, .062, .05)), ellipsoid(A + V(0, -.01, -.01), (.054, .058, .045)), ellipsoid(A + toe + V(0, -.07, -.06), (.058, .085, .042)),
                                        ellipsoid(A + toe * 1.6 + V(0, -.15, -.07), (.054, .062, .030)), loft([A + toe * 1.6 + V(0, -.18, -.074), A + toe * 1.8 + V(0, -.245, -.07)], [(.036, .022), (.004, .004)], 12)])
        part("foot." + n, "Sabaton edges." + n, [loft([A + toe * f + V(x * w, y + .02 * abs(x), -.06 + h * math.sqrt(max(0, 1 - x * x))) for x in np.linspace(-1, 1, 13)], [.0055] * 13, 8, up=V(0, 1, 0)) for f, y, w, h in ((1, -.055, .060, .045), (1.3, -.105, .058, .034), (1.6, -.15, .056, .023))], "Edge")
    add_sword(part)
    return parts


# Motion ----------------------------------------------------------------------

class Pose(studio.Armed):
    """The first angle of jaw is how far its visor has dropped open."""
    rest, held = REST, "sword"
    start = dict(
        hips=(0, 0, -.04), hips_turn=(0, 0, 0), spine=(3, 0, 0), chest=(5, 0, 0), neck=(2, 0, 0), head=(-1, 0, 0), jaw=(0, 0, 0),
        hand_l=(.42, -.2, 1.0), hand_r=(-.38, -.15, .90), blade=(.12, -.24, .95), flat=(0, 0, 0), elbow_l=(.9, .7, -.1), elbow_r=(-.9, .7, -.1),
        foot_l=(.18, .05, .1), foot_r=(-.17, -.07, .1), toe_l=(0, 0, 14), toe_r=(0, 0, -12), knee_l=(.2, -1, 0), knee_r=(-.18, -1, 0))


READY = Pose()


def stand():
    """Hardly moving, as nothing in it breathes."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(.004 * c, 0, -.04 + .004 * a), chest=(5 - a, .5 * c, 0), head=(-1 + a, 0, 5 * c), hand_l=(.42, -.2, 1.0 + .008 * a), hand_r=(-.38, -.15, .90 + .008 * a), blade=(.12 + .02 * c, -.24, .95))


def walk():
    """Heavily, leaning from one foot onto the other."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def foot(phase, x):
            y, lift = -.23 * math.cos(phase), max(0, -math.sin(phase))
            return (x, y - .01, .1 + .12 * lift + .03 * max(0, -math.cos(phase)) ** 3), (18 * lift * math.cos(phase) - 12 * max(0, math.cos(phase)) ** 3 + 16 * max(0, -math.cos(phase)) ** 3, 0, 11 if x > 0 else -11)
        (fl, tl), (fr, tr) = foot(a, .15), foot(a + math.pi, -.15)
        c, s = math.cos(a), math.sin(a)
        yield READY.but(hips=(.035 * s, -.01, -.06 - .02 * math.cos(2 * a)), hips_turn=(3, 4 * s, 7 * c), spine=(5, -1.5 * s, -4 * c), chest=(7, -4 * s, -9 * c), head=(-4, 1.5 * s, 5 * c), foot_l=fl, foot_r=fr, toe_l=tl, toe_r=tr,
                        hand_l=(.42, -.2 + .05 * c, 1.0 + .015 * s), blade=(.16 + .05 * s, -.3 + .06 * c, .93), hand_r=(-.38, -.1 - .16 * c, .91 + .03 * abs(c)))


# Both hands above its head, or near enough.
LIFTED = READY.but(hips=(.03, .06, -.05), hips_turn=(-3, 0, 12), spine=(-5, 2, 8), chest=(-10, 4, 14), neck=(4, 0, -8), head=(8, -3, -14), hand_l=(.36, .02, 1.66), blade=(-.62, .5, .60), elbow_l=(1, .2, -.2),
                   hand_r=(-.44, -.3, 1.14), elbow_r=(-1, .4, -.3), foot_l=(.2, .16, .1), foot_r=(-.17, -.13, .1))


def heave():
    out = READY.but(hand_l=(.5, -.14, 1.30), blade=(.42, .15, .89), chest=(0, 3, 6), elbow_l=(1, .5, -.4), hips=(.03, .02, -.05))
    yield READY.to(out, .55)
    yield out.to(LIFTED, .4).but(blade=(.15, .3, .94))
    yield out.to(LIFTED, .85).but(blade=(-.35, .45, .82))
    yield LIFTED
    yield LIFTED.but(hand_l=(.34, .06, 1.64), blade=(-.74, .52, .42), chest=(-13, 5, 19), spine=(-7, 2, 9), hips=(.03, .08, -.07))


STRUCK = READY.but(hips=(-.02, -.15, -.14), hips_turn=(9, 0, -8), spine=(13, -2, -8), chest=(17, -5, -18), neck=(-4, 0, 8), head=(-14, 3, 14), hand_l=(.12, -.52, 1.14), blade=(-.62, -.68, .02), flat=(0, -2, 1), elbow_l=(1, .3, -.25),
                   hand_r=(-.48, .12, 1.0), elbow_r=(-.8, 1, 0), foot_l=(.19, .24, .13), toe_l=(20, 0, 14), foot_r=(-.17, -.3, .1))


def swing():
    low = STRUCK.but(hand_l=(-.08, -.46, .88), blade=(-.72, -.42, -.50), chest=(23, -7, -26), spine=(16, -2, -10), hips=(-.03, -.16, -.16), elbow_l=(1, .1, .1))
    yield STRUCK
    yield STRUCK.to(low, .75)
    yield low
    yield low.but(hand_l=(-.10, -.43, .87), blade=(-.76, -.3, -.46), chest=(21, -6, -25))
    yield low.to(READY, .4).but(blade=(-.5, -.65, .2), hand_l=(.08, -.45, .97))
    yield low.to(READY, .8).but(blade=(-.08, -.5, .82), hand_l=(.32, -.3, 1.0))


def stagger():
    """Knocked back so hard that its visor drops, and shows that nobody is in there."""
    thrown = READY.but(hips=(-.03, .15, -.10), hips_turn=(-8, -3, 6), spine=(-10, -4, 8), chest=(-15, -6, 14), neck=(-4, 0, 0), head=(-6, -6, 0), jaw=(135, 0, 0), hand_l=(.58, .0, 1.3), blade=(.42, .2, .86), elbow_l=(.4, .6, -1),
                       hand_r=(-.6, -.12, 1.24), elbow_r=(-.3, .6, -1), foot_l=(.22, .27, .1), foot_r=(-.18, -.1, .13), toe_r=(-20, 0, -12), toe_l=(0, 0, 20))
    slumped = READY.but(hips=(.02, .1, -.14), hips_turn=(4, 3, 0), spine=(9, 3, 0), chest=(11, 5, 4), neck=(2, 0, 0), head=(-8, 5, -4), jaw=(162, 0, 0), hand_l=(.46, -.24, .84), blade=(.22, -.42, -.62),
                        hand_r=(-.42, -.26, .80), foot_l=(.22, .22, .1), foot_r=(-.19, -.12, .1), toe_l=(0, 0, 20))
    yield READY.to(thrown, .7).but(jaw=(70, 0, 0))
    yield thrown
    yield thrown.to(slumped, .6).but(jaw=(172, 0, 0), blade=(.42, -.8, .12))
    yield slumped
    # Still open at the last, as it is in ice.
    yield slumped.to(READY, .6).but(jaw=(164, 0, 0), blade=(.24, -.62, .4), hand_l=(.45, -.26, .95))


# Coming apart begins from here.
UNDONE = READY.but(chest=(-5, -3, 6), head=(-10, -4, 4), hips=(0, .05, -.05), hand_l=(.46, -.1, 1.12), blade=(.42, -.1, .85), hand_r=(-.48, -.1, 1.05), jaw=(20, 0, 0))


def animate(scene, b, rig, parts):
    nobody = lambda: iter([UNDONE] * len(skeleton.FALLING))
    end = studio.key_motions(scene, rig, bones(), [stand, walk, heave, swing, stagger, nobody])
    first = end - len(skeleton.FALLING)
    pieces = skeleton.fall(scene, parts, first, UNDONE, sword=((-1.1, .25, .4), (.6, 3.4, .5), .26))
    for _, ob in parts:
        show(ob, [(1, True), (first, False)])
    for ob in pieces:
        # What bends at a joint would only be a ball by itself.
        last = 0 if "joint" in ob.name else 3 if "ire" in ob.name else None
        show(ob, [(1, False), (first, True)] + ([] if last is None else [(first + last, False)]))
    # The runes stay where they are cut, but nothing lights them.
    studio.go_dark(b.materials["Rune"], end)


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame, of which the game makes 2.9
FRAME = 256         # and pixels
EYE = V(0, -8, 1)   # where the camera is
SOLE = .03          # how far below the ground the picture starts, for a foot that comes forward


def build():
    scene = studio.new_scene("Ironbound")
    b = studio.Builder(scene, make_materials(), flat=("Blade",))
    parts = build_parts(b)
    rig = studio.build_rig(scene, "Ironbound rig", bones(), parts)
    animate(scene, b, rig, parts)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, SOLE)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
