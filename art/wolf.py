"""Builds the wolf in Blender: its body, fur, rig and animation.

    blender --background --python art/wolf.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). A wolf charges straight at the viewer, but it also
circles and runs off, so unlike the others it is seen from the side and from
behind too.
"""
import math
import os
import sys

import numpy as np

# Blender does not look beside the script by itself.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
import studio
from studio import SIDES, V, ellipsoid, loft, paw_at, sided

ROWS = studio.RUNNING

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Grey": 0, "Stone": 60, "Bone": 150, "Gold": 150, "Red": 200}


def make_materials():
    make = studio.material
    pale = (.36, .34, .31)
    return {
        "Coat": make("Coat", (.05, .05, .056), (.27, .265, .27), (.01, .01, .012), .85, scale=9, under=(pale, .34, .66)),
        # Its cheeks and muzzle are pale, and its brow and nose dark.
        "Face": make("Face", (.085, .085, .09), (.30, .295, .30), (.012, .012, .014), .85, scale=16,
                     stains=[(pale, V(s * .075, -.68, .84), .06) for s in (1, -1)] + [(pale, V(0, -.86, .8), .055)]),
        "Dark": make("Wolf dark", (.012, .012, .014), (.03, .03, .034), (.004, .004, .005), .45),
        "Ear": make("Wolf ear", (.10, .075, .07), (.17, .13, .12), (.02, .015, .015), .8),
        "Mouth": make("Wolf mouth", (.16, .012, .01), (.32, .03, .025), (.03, .002, .002), .4),
        "Teeth": make("Wolf teeth", (.66, .58, .40), (.86, .80, .64), (.2, .14, .07), .4),
        "Eye": make("Wolf eye", (.85, .52, .04), (1, .68, .08), (.6, .3, .02), .3, glow=.8),
        "Blood": make("Blood", (.09, .004, .003), (.16, .008, .006), (.05, .002, .002), .25),
    }


# The wolf at rest: standing, with its tail straight out ----------------------

HIP, KNEE, HEEL, TOES = V(.105, .34, .62), V(.135, .2, .42), V(.12, .43, .235), V(.125, .37, .03)
SHOULDER, ELBOW, WRIST, CLAWS = V(.12, -.28, .6), V(.14, -.17, .42), V(.13, -.215, .165), V(.13, -.255, .03)
NAPE = V(0, -.55, .87)
TAIL = [V(0, .46, .72).lerp(V(0, .98, .68), i / 5) for i in range(6)]

BONES = [("hips", None, V(0, .46, .7), V(0, .22, .72)), ("belly", "hips", V(0, .22, .72), V(0, -.04, .7)), ("chest", "belly", V(0, -.04, .7), V(0, -.32, .67)),
         ("neck", "chest", V(0, -.32, .67), NAPE), ("head", "neck", NAPE, V(0, -.92, .84)), ("jaw", "head", V(0, -.63, .845), V(0, -.87, .8))]
BONES += [(f"tail{i + 1}", f"tail{i}" if i else "hips", TAIL[i], TAIL[i + 1]) for i in range(5)]
for _n, _s in SIDES:
    BONES += [("thigh." + _n, "hips", sided(HIP, _s), sided(KNEE, _s)), ("shin." + _n, "thigh." + _n, sided(KNEE, _s), sided(HEEL, _s)), ("hindpaw." + _n, "shin." + _n, sided(HEEL, _s), sided(TOES, _s)),
              ("arm." + _n, "chest", sided(SHOULDER, _s), sided(ELBOW, _s)), ("forearm." + _n, "arm." + _n, sided(ELBOW, _s), sided(WRIST, _s)), ("forepaw." + _n, "forearm." + _n, sided(WRIST, _s), sided(CLAWS, _s))]
REST = {name: (parent, head, tail) for name, parent, head, tail in BONES}


def weigh(points):
    return studio.nearest(points, {n: b for n, b in REST.items() if n[:4] not in ("tail", "hind") and n[:7] != "forepaw" and n != "jaw"}, .035, (.02, .07), (.72, .2))


def lie(at, rough):
    """Which way the fur grows somewhere, and how long it is: longest about the
    neck, and short down the legs."""
    low = min(1, max(0, (.5 - at.z) / .14))
    ruff = min(1, max(0, (-.3 - at.y) / .15))
    return rough + V(at.x * 2.5 * ruff, 1, -.3 - .5 * ruff).lerp(V(0, .25, -1), low), np.interp(at.y, [-.6, -.45, -.3, -.1, .2, .5], [.07, .1, .085, .06, .05, .06]) * (1 - .7 * low)


def lie_face(at, rough):
    return rough + V(at.x * 5, 1, -.1), np.interp(at.y, [-.92, -.78, -.7, -.62, -.52], [.006, .012, .022, .05, .08])


def lie_tail(at, rough):
    return rough * 1.5 + V(at.x * 9, 1, (at.z - .7) * 9), .1


def grow(ob):
    """Make the head bigger than life, to be told at a distance."""
    for v in ob.data.vertices:
        d = v.co - NAPE
        v.co = NAPE + V(d.x * 1.42, d.y * 1.14, d.z * 1.22)


def build_parts(b):
    parts, rng = [], np.random.default_rng(8)
    def part(bone, name, shapes, material, **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]
    tufts = []

    body = [ellipsoid(V(0, .33, .635), (.14, .17, .145)), ellipsoid(V(0, .12, .64), (.125, .24, .12)), ellipsoid(V(0, -.13, .595), (.165, .26, .185)), ellipsoid(V(0, -.32, .6), (.155, .14, .165)),
            ellipsoid(V(0, -.24, .73), (.09, .16, .08)), loft([V(0, -.27, .65), V(0, -.42, .755), V(0, -.55, .865)], [(.15, .15), (.14, .13), (.115, .1)], up=V(0, 0, 1))]
    for _, s in SIDES:
        body += [ellipsoid(sided(V(.098, .32, .54), s), (.066, .115, .15)), loft([sided(HIP, s), sided(KNEE, s)], [.09, .06]), ellipsoid(sided(KNEE, s), (.05, .055, .055)),
                 loft([sided(KNEE, s), sided(KNEE.lerp(HEEL, .5), s), sided(HEEL, s)], [.057, .04, .029]),
                 ellipsoid(sided(V(.115, -.25, .57), s), (.057, .09, .14)), loft([sided(SHOULDER, s), sided(ELBOW, s), sided(ELBOW.lerp(WRIST, .5), s), sided(WRIST, s)], [.068, .052, .04, .032])]
    skin = part(None, "Body", body, "Coat", fuse=.013)
    parts[-1] = (weigh([v.co for v in skin.data.vertices]), skin)
    hair, roots = studio.fur(b, skin, "Coat", 13000, rng, lie, .0055)
    parts.append((weigh(roots), hair))

    # The head, all of it a size too small until 'grow'.
    skull = [ellipsoid(V(0, -.61, .9), (.082, .105, .078)), loft([V(0, -.65, .885), V(0, -.75, .868), V(0, -.85, .855), V(0, -.895, .85)], [(.06, .052), (.04, .038), (.033, .031), (.023, .022)], up=V(0, 0, 1))]
    for _, s in SIDES:
        skull += [ellipsoid(sided(V(.052, -.6, .866), s), (.045, .075, .054)), ellipsoid(sided(V(.04, -.69, .934), s), (.026, .04, .013), (.2, s * .35, 0))]
    face = part("head", "Head", skull, "Face", fuse=.0075)
    hair, _ = studio.fur(b, face, "Face", 3600, rng, lie_face, .004)
    parts.append(("head", hair))
    part("head", "Nose", [ellipsoid(V(0, -.905, .862), (.021, .016, .016))], "Dark")
    part("head", "Palate", [ellipsoid(V(0, -.765, .84), (.031, .12, .014))], "Mouth")
    part("jaw", "Jaw", [loft([V(0, -.62, .838), V(0, -.72, .82), V(0, -.82, .812), V(0, -.868, .815)], [(.045, .022), (.034, .018), (.025, .014), (.014, .009)], up=V(0, 0, 1))], "Face", fuse=.006)
    hair, _ = studio.fur(b, parts[-1][1], "Face", 500, rng, lambda at, rough: (rough + V(0, 1, -.3), .018), .004)
    parts.append(("jaw", hair))
    part("jaw", "Tongue", [ellipsoid(V(0, -.77, .834), (.02, .085, .008))], "Mouth")
    def fang(x, y, z, tall, wide):
        return loft([V(x, y, z), V(x, y - .003, z + tall * .5), V(x, y + .004, z + tall)], [wide, wide * .75, wide * .12], 8, up=V(0, 1, 0))
    part("head", "Upper teeth", [fang(s * .023, -.868, .848, -.042, .0075) for _, s in SIDES] + [fang(x, -.886, .842, -.014, .0045) for x in (-.012, -.004, .004, .012)]
         + [fang(s * (.028 + .0016 * k), -.84 + .024 * k, .846, -.017, .007) for _, s in SIDES for k in range(5)], "Teeth")
    part("jaw", "Lower teeth", [fang(s * .0165, -.856, .818, .034, .0065) for _, s in SIDES] + [fang(x, -.864, .818, .011, .004) for x in (-.007, 0, .007)]
         + [fang(s * (.022 + .002 * k), -.83 + .024 * k, .824, .014, .006) for _, s in SIDES for k in range(5)], "Teeth")
    for n, s in SIDES:
        eye = sided(V(.043, -.698, .912), s)
        part("head", "Eye rim." + n, [ellipsoid(eye + V(0, .004, 0), (.024, .013, .0175), (0, -s * .4, 0))], "Dark")
        part("head", "Eye." + n, [ellipsoid(eye + V(0, -.005, 0), (.0165, .01, .0115), (0, -s * .4, 0))], "Eye")
        root, tip = sided(V(.054, -.575, .945), s), sided(V(.078, -.56, 1.05), s)
        part("head", "Ear." + n, [loft([root, root.lerp(tip, .45), tip], [(.036, .02), (.03, .014), (.004, .004)], up=V(0, 1, 0))], "Face")
        part("head", "Inner ear." + n, [loft([p + V(0, -.012, 0) for p in (root.lerp(tip, .08), root.lerp(tip, .45), root.lerp(tip, .86))], [(.024, .011), (.018, .007), (.002, .002)], up=V(0, 1, 0))], "Ear")

        heel, toes, wrist, claws = [sided(p, s) for p in (HEEL, TOES, WRIST, CLAWS)]
        def paw(back, front, r):
            shapes = [loft([back + V(0, 0, .015), back.lerp(front, .55), front + V(0, .01, .012)], [r * 1.05, r * .92, r * 1.3], up=V(0, 1, 0)), ellipsoid(front + V(0, -.012, 0), (r * 1.55, .045, .026))]
            return shapes + [ellipsoid(front + V((i - 1.5) * r * .85, -.05 + .008 * abs(i - 1.5), -.006), (.0125, .024, .017)) for i in range(4)]
        def nails(front, r):
            return [loft([front + V((i - 1.5) * r * .8, -.068 + .008 * abs(i - 1.5), -.002), front + V((i - 1.5) * r * .84, -.094 + .008 * abs(i - 1.5), -.02)], [.006, .0015], 6, up=V(1, 0, 0)) for i in range(4)]
        for bone, back, front, r in (("hindpaw." + n, heel, toes, .025), ("forepaw." + n, wrist, claws, .028)):
            foot = part(bone, bone, paw(back, front, r), "Coat", fuse=.007)
            hair, _ = studio.fur(b, foot, "Coat", 420, rng, lambda at, rough: (rough + V(0, .1, -1), float(np.interp(at.z, [.03, .1], [.012, .034]))), .0055)
            parts.append((bone, hair))
            part(bone, bone + " nails", nails(front, r), "Dark")
    for bone, ob in parts:
        if bone in ("head", "jaw"):
            grow(ob)

    # The tail, a brush.
    along = lambda points: np.array([(p.y - TAIL[0].y) / (TAIL[-1].y - TAIL[0].y) * 5 for p in points])
    def hold(points):
        a = np.clip(along(points), .5, 4.5)
        return {f"tail{i + 1}": np.clip(1 - np.abs(a - i - .5), 0, 1) for i in range(5)}
    tail = part(None, "Tail", [loft([TAIL[0].lerp(TAIL[-1], t) for t in np.linspace(-.06, .93, 16)], [float(np.interp(t, [-.06, .15, .5, .8, .93], [.045, .05, .066, .05, .014])) for t in np.linspace(-.06, .93, 16)], up=V(0, 0, 1))], "Coat")
    parts[-1] = (hold([v.co for v in tail.data.vertices]), tail)
    hair, roots = studio.fur(b, tail, "Coat", 2200, rng, lie_tail, .0055)
    parts.append((hold(roots), hair))
    return parts


# Motion ----------------------------------------------------------------------

class Pose(studio.Beast):
    rest, middle, splay = REST, V(0, 0, .6), (.12, .15)
    start = dict(
        at=(0, .1, 0), heading=(0, 0, 0), roll=(0, 0, 0), hips=(0, 0, -.03), hips_turn=(0, 0, 0), belly=(0, 0, 0), chest=(2, 0, 0), neck=(26, 0, 0), head=(-20, 0, 0), jaw=(2, 0, 0),
        hind_l=HEEL, hind_r=sided(HEEL, -1), fore_l=WRIST, fore_r=sided(WRIST, -1), hind_tilt=(0, 0, 0), fore_tilt=(0, 0, 0),
        tail=(-48, 0, 8), curl=(-3, 0, 2), wave=(0, 0, 0))


READY = Pose()


def stand():
    """Head low, and watching."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(hips=(0, 0, -.035 + .006 * a), chest=(2 - a, 0, 0), neck=(26 + 3 * a, 0, 4 * c), head=(-20 - 2 * a, 3 * c, 3 * c), jaw=(3 + 3 * max(0, a), 0, 0), wave=(5, 90 * i, 0))


def gallop(at=(0, .1, 0), turn=0, neck=(0, 0, 0), head=(0, 0, 0)):
    """The hind legs come up past the front ones, and then all of it stretches
    out. It goes the way that turn says, and looks where neck and head do."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def paw(rest, s, phase, far, high):
            c, lift = math.cos(phase), max(0, -math.sin(phase))
            return paw_at(rest, s, -far * c, high * lift + .05 * max(0, -c)), 38 * max(0, -c) + 50 * lift * math.cos(phase - .6) - 20 * max(0, c) ** 3
        (hl, thl), (hr, thr) = paw(HEEL, 1, a, .3, .13), paw(HEEL, -1, a - .5, .3, .13)
        (fl, tfl), (fr, tfr) = paw(WRIST, 1, a + math.pi, .3, .15), paw(WRIST, -1, a + math.pi - .5, .3, .15)
        gather = math.cos(a - .2)
        yield READY.but(at=at, heading=(0, 0, turn + 2 * math.sin(a)), roll=(0, 3 * math.sin(a + .8), 0), hips=(0, -.04 * gather, .01 - .05 * gather), hips_turn=(-10 * gather + 4 * math.sin(a), 0, 0), belly=(11 * gather, 0, 0), chest=(8 * gather + 2, 0, 0),
                        neck=V(24 - 8 * gather, 0, 0) + V(*neck), head=V(-20 - 3 * gather, 0, 0) + V(*head), jaw=(11 + 3 * math.sin(a), 0, 0),
                        hind_l=hl, hind_r=hr, fore_l=fl, fore_r=fr, hind_tilt=(thl, thr, 0), fore_tilt=(tfl, tfr, 0), tail=(-20 + 10 * gather, 0, 5), curl=(3 + 3 * math.sin(a), 0, 0), wave=(6, 45 * i, 0))


def walk():
    return gallop()


def circle():
    """Going past to the left, with its eyes on the viewer."""
    return gallop(at=(-.1, -.15, 0), turn=-90, neck=(-6, 0, 34), head=(4, 0, 42))


def flee():
    return gallop(at=(0, .4, 0), turn=180, neck=(-4, 0, 0))


COILED = READY.but(at=(0, .22, 0), hips=(0, .05, -.15), hips_turn=(7, 0, 0), belly=(-3, 0, 0), chest=(5, 0, 0), neck=(20, 0, 0), head=(-24, 0, 0), jaw=(24, 0, 0), tail=(-12, 0, 6), curl=(2, 0, 2),
                   fore_l=paw_at(WRIST, 1, -.1, 0, .03), fore_r=paw_at(WRIST, -1, -.05, 0, .03), hind_l=paw_at(HEEL, 1, -.03, -.03, .02), hind_r=paw_at(HEEL, -1, .02, -.03, .02))


def crouch():
    yield READY.to(COILED, .5).but(jaw=(18, 0, 0))
    yield COILED
    yield COILED.but(hips=(0, .08, -.18), jaw=(30, 0, 0), head=(-26, 4, 0), wave=(8, 0, 0))
    yield COILED.but(hips=(0, .09, -.19), jaw=(34, 0, 0), head=(-26, -4, 0), wave=(8, 150, 0))
    # Off its front feet as it springs.
    yield COILED.but(at=(0, 0, .04), hips=(0, .02, -.1), hips_turn=(-20, 0, 0), chest=(-4, 0, 0), neck=(22, 0, 0), head=(-10, 0, 0), jaw=(42, 0, 0), fore_l=paw_at(WRIST, 1, -.2, .22), fore_r=paw_at(WRIST, -1, -.14, .14), fore_tilt=(-15, -10, 0))


# In mid-air, most of the way to the viewer, and so higher up and larger.
SPRUNG = COILED.but(at=(0, -1.5, .3), hips=(0, 0, 0), hips_turn=(-24, 0, 0), belly=(-4, 0, 0), chest=(2, 0, 0), neck=(22, 0, 0), head=(-2, 0, 0), jaw=(44, 0, 0), tail=(10, 0, 8), curl=(4, 0, 0),
                    fore_l=(.2, -.62, .62), fore_r=(-.19, -.56, .7), fore_tilt=(-50, -55, 0), hind_l=paw_at(HEEL, 1, .22, .12, .05), hind_r=paw_at(HEEL, -1, .16, .06, .05), hind_tilt=(60, 55, 0))


def spring():
    """A bite, and then round to be off again."""
    yield SPRUNG
    yield SPRUNG.but(at=(0, -1.35, .22), hips_turn=(-18, 0, 0), neck=(24, 0, -14), head=(4, 14, -14), jaw=(4, 0, 0), fore_l=(.18, -.56, .46), fore_r=(-.17, -.54, .52))
    landed = COILED.but(at=(0, -.2, 0), hips=(0, 0, -.08), hips_turn=(8, 0, 0), jaw=(12, 0, 0))
    yield SPRUNG.to(landed, .65).but(jaw=(10, 0, 0), heading=(0, 0, -14))
    yield landed.but(heading=(0, 0, -48), chest=(6, 0, -14), neck=(20, 0, -16), at=(-.05, 0, 0))
    yield READY.but(at=(-.1, .1, 0), heading=(0, 0, -105), chest=(4, 0, -12), neck=(20, 0, -16), jaw=(8, 0, 0), hips=(0, 0, -.06), fore_l=paw_at(WRIST, 1, -.2, .1), fore_r=paw_at(WRIST, -1, .1, 0), hind_l=paw_at(HEEL, 1, -.15), hind_r=paw_at(HEEL, -1, .1, .04), tail=(-30, 0, 16))
    yield READY.but(at=(-.05, .1, 0), heading=(0, 0, -155), chest=(4, 0, -6), neck=(20, 0, -8), hips=(0, 0, -.04), fore_l=paw_at(WRIST, 1, .1, .0), fore_r=paw_at(WRIST, -1, -.2, .1), hind_l=paw_at(HEEL, 1, .1, .05), hind_r=paw_at(HEEL, -1, -.15), tail=(-30, 0, 10))


def stagger():
    """Knocked back onto its haunches with its head flung aside, and up again."""
    thrown = READY.but(at=(.08, .2, 0), heading=(0, 0, -34), roll=(0, -20, 0), hips=(0, .04, -.2), hips_turn=(-14, 0, 6), belly=(-4, 0, -6), chest=(-2, 0, -14), neck=(-6, 0, -26), head=(-8, -24, -24), jaw=(40, 0, 0),
                       fore_l=paw_at(WRIST, 1, -.14, .2, .06), fore_r=paw_at(WRIST, -1, -.04, .03, .05), hind_l=paw_at(HEEL, 1, -.12, -.1, .05), hind_r=paw_at(HEEL, -1, -.06, -.1, .05), fore_tilt=(20, 0, 0), tail=(-40, 0, 24))
    bowed = READY.but(at=(.05, .2, 0), heading=(0, 0, -22), roll=(0, -8, 0), hips=(0, .02, -.12), hips_turn=(8, 0, 0), chest=(12, 0, 0), neck=(38, 0, 12), head=(8, 16, 16), jaw=(14, 0, 0), fore_l=paw_at(WRIST, 1, -.14, 0, .08), fore_r=paw_at(WRIST, -1, -.02, 0, .06), tail=(-62, 0, 6))
    yield READY.to(thrown, .65).but(jaw=(32, 0, 0))
    yield thrown
    yield thrown.to(bowed, .6)
    yield bowed
    yield bowed.to(READY, .55).but(head=(-10, -14, -10), jaw=(16, 0, 0))


def fall():
    """Its legs go from under it, and it rolls onto its side."""
    hit = READY.but(at=(0, .2, .03), heading=(0, 0, -30), roll=(0, -16, 0), hips=(0, 0, -.05), hips_turn=(-6, 0, 0), chest=(-4, 0, -8), neck=(-14, 0, -14), head=(-20, -10, -12), jaw=(46, 0, 0), fore_l=paw_at(WRIST, 1, -.16, .24, .05), fore_r=paw_at(WRIST, -1, -.06, .1, .03), tail=(-10, 0, 14))
    down = READY.but(at=(.06, .3, -.2), heading=(0, 0, -62), roll=(0, -42, 0), hips=(0, 0, -.1), hips_turn=(2, 0, 0), belly=(4, 0, 0), chest=(8, 0, -4), neck=(20, 0, -8), head=(-6, -10, -8), jaw=(30, 0, 0),
                     fore_l=(.14, -.52, .42), fore_r=(-.02, -.4, .34), hind_l=(.14, .1, .36), hind_r=(-.02, .22, .3), fore_tilt=(20, 30, 0), hind_tilt=(20, 25, 0), tail=(-18, 0, 20))
    limp = READY.but(at=(.02, .42, -.47), heading=(0, 0, -80), roll=(0, -91, 0), hips=(0, 0, 0), hips_turn=(-4, 0, 0), belly=(5, 0, 0), chest=(6, 0, 3), neck=(16, 0, 9), head=(-10, 0, 8), jaw=(20, 0, 0),
                     fore_l=(.06, -.5, .25), fore_r=(-.07, -.36, .2), hind_l=(.07, .2, .22), hind_r=(-.07, .36, .2), fore_tilt=(25, 45, 0), hind_tilt=(15, 30, 0), tail=(-34, 0, -4), curl=(-4, 0, -2))
    yield READY.to(hit, .6)
    yield hit
    yield hit.to(down, .6)
    yield down
    yield down.to(limp, .55).but(at=(.05, .36, -.34))
    # A bounce, as it lands.
    yield limp.but(at=(.02, .42, -.44), fore_l=(.12, -.52, .34), hind_l=(.13, .18, .3), head=(-18, 0, 0), jaw=(28, 0, 0), tail=(-20, 0, -14))
    yield limp.but(jaw=(24, 0, 0), fore_l=(.08, -.51, .27))
    yield limp


# Blood under it, as shares of the full pool, for each frame of the fall.
POOL = [0, 0, 0, 0, 0, .45, .8, 1]


def animate(scene, b, rig):
    end = studio.key_motions(scene, rig, BONES, [stand, walk, crouch, spring, stagger, fall, circle, flee])
    blood = b.mesh("Blood", [ellipsoid(V(0, 0, 0), (.4, .2, .006)), ellipsoid(V(-.3, -.04, 0), (.18, .12, .006)), ellipsoid(V(.28, .03, 0), (.2, .13, .006))], "Blood")
    blood.location = V(-.12, .16, .004)
    studio.bleed(blood, end, POOL)
    studio.go_dark(b.materials["Eye"], end)


# Scene -----------------------------------------------------------------------

SPAN = 2.5          # metres across and up a frame; the game's billboard is as big
FRAME = 256         # and pixels
EYE = V(0, -7.6, 2.45)  # looking down a little
LOOK = V(0, 0, 1.19)


def build():
    scene = studio.new_scene("Wolf")
    b = studio.Builder(scene, make_materials())
    parts = build_parts(b)
    rig = studio.build_rig(scene, "Wolf rig", BONES, parts)
    animate(scene, b, rig)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, look=LOOK)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS, ROWS)
