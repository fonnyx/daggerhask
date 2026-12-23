"""Builds the giant rat in Blender: its body, fur, rig and animation.

    blender --background --python art/rat.py -- [--blend FILE] [--sheet FILE]

--blend saves the scene, and --sheet renders every frame into the sheet that the
game embeds (see sheet.py). It runs straight at the viewer, with its tail held
up to show over its back.
"""
import math
import os
import sys

import bpy
import numpy as np
from mathutils import Euler, Matrix, Vector

# Blender does not look beside the script by itself.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.dont_write_bytecode = True
import studio
from studio import MOTIONS, SIDES, V, box, curve, ellipsoid, frame_of, loft, sided, two_bones

# Ramps for its colours, and what each costs; see sheet.py.
RAMPS = {"Brown": 0, "Skin": 70, "Red": 200, "Bone": 150, "Tan": 120, "Stone": 200}


def make_materials():
    make = studio.material
    return {
        "Fur": make("Fur", (.045, .018, .007), (.27, .125, .045), (.012, .006, .003), .8, scale=11, under=((.27, .16, .08), .06, .15)),
        "Skin": make("Rat skin", (.28, .10, .055), (.50, .21, .125), (.08, .025, .015), .5, scale=30),
        "Mouth": make("Mouth", (.16, .012, .01), (.30, .025, .02), (.03, .002, .002), .4),
        "Teeth": make("Rat teeth", (.62, .50, .26), (.80, .70, .45), (.2, .12, .04), .4),
        "Eye": make("Rat eye", (.6, .006, .004), (.8, .012, .008), (.6, .006, .004), .3, glow=.55),
        "Blood": make("Blood", (.09, .004, .003), (.16, .008, .006), (.05, .002, .002), .25),
        "Hollow": make("Rat hollow", (.012, .009, .007), (.02, .015, .011), (.004, .003, .003), 1),
    }


# The rat at rest: standing, with its tail straight out ------------------------

HIP, KNEE, HEEL, TOES = V(.07, .21, .23), V(.118, .1, .15), V(.1, .24, .06), V(.105, .1, .015)
SHOULDER, ELBOW, WRIST, CLAWS = V(.07, -.12, .2), V(.105, -.05, .125), V(.085, -.115, .035), V(.088, -.18, .012)
NECK = V(0, -.25, .25)                  # about which the head is made bigger
TAIL = [V(0, .33, .225).lerp(V(0, .93, .12), i / 7) for i in range(8)]

BONES = [("hips", None, V(0, .31, .24), V(0, .16, .265)), ("belly", "hips", V(0, .16, .265), V(0, 0, .265)), ("chest", "belly", V(0, 0, .265), V(0, -.17, .245)),
         ("neck", "chest", V(0, -.17, .245), V(0, -.26, .26)), ("head", "neck", V(0, -.26, .26), V(0, -.47, .225)), ("jaw", "head", V(0, -.305, .225), V(0, -.43, .197))]
BONES += [(f"tail{i + 1}", f"tail{i}" if i else "hips", TAIL[i], TAIL[i + 1]) for i in range(7)]
for _n, _s in SIDES:
    BONES += [("thigh." + _n, "hips", sided(HIP, _s), sided(KNEE, _s)), ("shin." + _n, "thigh." + _n, sided(KNEE, _s), sided(HEEL, _s)), ("hindpaw." + _n, "shin." + _n, sided(HEEL, _s), sided(TOES, _s)),
              ("arm." + _n, "chest", sided(SHOULDER, _s), sided(ELBOW, _s)), ("forearm." + _n, "arm." + _n, sided(ELBOW, _s), sided(WRIST, _s)), ("forepaw." + _n, "forearm." + _n, sided(WRIST, _s), sided(CLAWS, _s))]
REST = {name: (parent, head, tail) for name, parent, head, tail in BONES}


def weigh(points):
    """How much each bone of the body moves some points: mostly the nearest."""
    p, out = np.array(points), {}
    for name, (_, a, b) in REST.items():
        if name[:4] in ("tail", "hind", "fore") and not name.startswith("forearm") or name == "jaw":
            continue
        a, b = np.array(a), np.array(b)
        t = np.clip((p - a) @ (b - a) / ((b - a) @ (b - a)), 0, 1)
        d = np.linalg.norm(p - a - t[:, None] * (b - a), axis=1)
        w = (d + .012) ** -4.0
        if "." in name:
            # Legs do not pull on the other side, nor much on the back.
            s = 1 if name.endswith("L") else -1
            w = w * np.clip((p[:, 0] * s - .015) / .05, 0, 1) * np.clip((.3 - p[:, 2]) / .08, 0, 1)
        out[name] = w
    total = sum(out.values())
    return {n: w / total for n, w in out.items()}


def enlarge(ob):
    """Make the head bigger, and longer still, coming in gradually at the neck."""
    for v in ob.data.vertices:
        t = min(1, max(0, (-.2 - v.co.y) / .1))
        d = v.co - NECK
        v.co = NECK + V(d.x * (1 + .16 * t), d.y * (1 + .3 * t), d.z * (1 + .14 * t))


def fur(b, skin, count, rng):
    """Tufts all over a mesh, lying back along it. Returns them and their weights."""
    me = skin.data
    area = np.array([f.area for f in me.polygons])
    verts, faces, roots, tints = [], [], [], []
    for i in rng.choice(len(area), count, p=area / area.sum()):
        f = me.polygons[int(i)]
        corners = [me.vertices[k].co for k in f.vertices]
        mix = rng.dirichlet(np.ones(len(corners)))
        at = sum((c * float(m) for c, m in zip(corners, mix)), V(0, 0, 0))
        n = f.normal
        # Down the legs, and back along everything else.
        low = min(1, max(0, (.15 - at.z) / .05))
        flow = V(*(rng.normal(size=3) * .22)) + V(0, 1, -.25).lerp(V(0, .2, -1), low)
        flow = (flow - n * flow.dot(n)).normalized()
        long = np.interp(at.y, [-.47, -.33, -.2, 0, .3], [.008, .016, .04, .042, .05]) * (1 - .6 * low) * rng.uniform(.6, 1.25)
        across = flow.cross(n) * (.0036 * rng.uniform(.8, 1.3))
        k = len(verts)
        root, middle = at - n * .003, at + flow * long * .5 + n * long * .2
        verts += [root - across, root + across, middle + across * .8, middle - across * .8, at + flow * long + n * long * .16]
        faces += [(k, k + 1, k + 2, k + 3), (k + 3, k + 2, k + 4)]
        # Each tuft is all one colour, and not quite that of its neighbours.
        roots += [at] * 5
        tints += [at + V(*(rng.normal(size=3) * .02))] * 5
    ob = b.mesh("Tufts", [(verts, faces)], "Fur")
    ob.data.attributes["rest"].data.foreach_set("vector", np.array(tints, np.float32).ravel())
    return ob, weigh(roots)


def build_parts(b):
    parts = []
    def part(bone, name, shapes, material, **kw):
        parts.append((bone, b.mesh(name, shapes, material, **kw)))
        return parts[-1][1]

    body = [ellipsoid(V(0, .2, .225), (.12, .16, .135)), ellipsoid(V(0, .06, .215), (.12, .19, .125)), ellipsoid(V(0, -.09, .215), (.098, .15, .108)),
            ellipsoid(V(0, -.2, .245), (.074, .1, .08)), ellipsoid(V(0, -.295, .262), (.066, .085, .062)),
            loft([V(0, -.3, .258), V(0, -.36, .247), V(0, -.42, .236), V(0, -.465, .23)], [(.058, .052), (.046, .04), (.031, .026), (.018, .015)], up=V(0, 0, 1)),
            loft([V(0, .3, .235), V(0, .37, .222)], [.055, .026])]
    for _, s in SIDES:
        body += [ellipsoid(sided(V(.036, -.33, .236), s), (.03, .045, .026)), ellipsoid(sided(V(.038, -.35, .287), s), (.023, .036, .0125), (.25, 0, 0)),
                 ellipsoid(sided(V(.082, .175, .19), s), (.052, .095, .098), (.5, 0, 0)), loft([sided(HIP, s), sided(KNEE, s)], [.06, .036]),
                 loft([sided(KNEE, s), sided(KNEE.lerp(HEEL, .5), s), sided(HEEL, s)], [.036, .026, .016]), ellipsoid(sided(KNEE, s), (.036, .038, .036)),
                 ellipsoid(sided(V(.066, -.105, .195), s), (.045, .06, .065)), loft([sided(SHOULDER, s), sided(ELBOW, s), sided(ELBOW.lerp(WRIST, .5), s), sided(WRIST, s)], [.042, .033, .022, .016])]
    skin = part(None, "Body", body, "Fur", fuse=.0085)
    enlarge(skin)
    weights = weigh([v.co for v in skin.data.vertices])
    tufts, tuft_weights = fur(b, skin, 11000, np.random.default_rng(5))
    parts[-1] = (weights, skin)
    parts.append((tuft_weights, tufts))

    part("jaw", "Jaw", [loft([V(0, -.29, .217), V(0, -.35, .208), V(0, -.41, .204), V(0, -.437, .207)], [(.043, .018), (.034, .015), (.02, .011), (.011, .008)], up=V(0, 0, 1))], "Fur", fuse=.006)
    part("jaw", "Tongue", [ellipsoid(V(0, -.375, .219), (.019, .05, .007))], "Mouth")
    part("jaw", "Lower teeth", [box(V(s * .0058, -.432, .223), (.0052, .004, .016), (.25, 0, 0)) for _, s in SIDES], "Teeth")
    part("head", "Palate", [ellipsoid(V(0, -.375, .222), (.029, .072, .013))], "Mouth")
    part("head", "Upper teeth", [box(V(s * .0078, -.456, .206), (.0072, .005, .021), (-.2, 0, 0)) for _, s in SIDES], "Teeth")
    part("head", "Nose", [ellipsoid(V(0, -.478, .234), (.0165, .014, .013))], "Skin")
    for n, s in SIDES:
        part("head", "Eye." + n, [ellipsoid(sided(V(.047, -.362, .272), s), (.0105, .013, .011))], "Eye")
        # A round, thin dish, open to the front and side.
        middle, out = sided(V(.057, -.258, .325), s), V(s * .7, -.68, .2).normalized()
        side = out.cross(V(0, 0, 1)).normalized(); up = side.cross(out)
        rim = lambda r, d: [middle + out * d + side * (r * math.cos(a)) + up * (r * 1.12 * math.sin(a)) for a in [2 * math.pi * k / 20 for k in range(20)]]
        rings = rim(.039, .01) + rim(.035, .003) + rim(.023, -.005) + [middle - out * .01] + rim(.039, .004) + rim(.026, -.012) + [middle - out * .02]
        faces = [(i * 20 + k, i * 20 + (k + 1) % 20, i * 20 + 20 + (k + 1) % 20, i * 20 + 20 + k) for i in (0, 1) for k in range(20)] + [(40 + k, 40 + (k + 1) % 20, 60) for k in range(20)]
        faces += [(61 + (k + 1) % 20, 61 + k, 81 + k, 81 + (k + 1) % 20) for k in range(20)] + [(81 + (k + 1) % 20, 81 + k, 101) for k in range(20)] + [((k + 1) % 20, k, 61 + k, 61 + (k + 1) % 20) for k in range(20)]
        part("head", "Ear." + n, [(rings, faces)], "Skin")

        heel, toes, wrist, claws = [sided(p, s) for p in (HEEL, TOES, WRIST, CLAWS)]
        def paw(back, front, r, spread):
            shapes = [loft([back, back.lerp(front, .5), front + V(0, .02, .004)], [r, (r * 1.15, r * .8), (r * 1.4, r * .6)], up=V(0, 0, 1))]
            for i in range(4):
                x = (i - 1.5) * spread
                shapes += [loft([front + V(x * .7, .02, .003), front + V(x, -.012, .008), front + V(x * 1.15, -.034, -.002)], [.0085, .0085, .006], 8, up=V(1, 0, 0))]
            return shapes
        part("hindpaw." + n, "Hind paw." + n, paw(heel, toes, .015, .016), "Skin")
        part("forepaw." + n, "Fore paw." + n, paw(wrist, claws + V(0, .025, 0), .013, .014), "Skin")

    for bone, ob in parts:
        if bone in ("head", "jaw"):
            enlarge(ob)

    # The tail, in rings. Every ring moves with the two bones that it is between.
    rings, count = [], 70
    for i in range(count + 1):
        t = i / count
        rings.append((TAIL[0].lerp(TAIL[-1], t), (.029 * (1 - t) ** .8 + .0065) * (1 if i % 2 else .88)))
    tail = part(None, "Tail", [loft([p for p, _ in rings], [r for _, r in rings], 10, up=V(0, 0, 1))], "Skin")
    along = np.array([(v.co.y - TAIL[0].y) / (TAIL[-1].y - TAIL[0].y) * 7 for v in tail.data.vertices])
    hold = {f"tail{i + 1}": np.clip(1 - np.abs(np.clip(along, .5, 6.5) - i - .5), 0, 1) for i in range(7)}
    parts[-1] = (hold, tail)
    return parts


# Motion ----------------------------------------------------------------------

class Pose:
    """Where everything is. Angles are degrees (nose down, lean to its left, turn
    to the viewer's right). at, heading and roll place the whole animal, and the
    rest is seen as it sees itself: paws are places for its heels and wrists. tail
    has the angle of its root, and curl what each bone of it adds."""

    def __init__(self, **kw):
        self.at = dict(
            at=V(0, .06, 0), heading=V(0, 0, 0), roll=V(0, 0, 0), hips=V(0, 0, -.015), hips_turn=V(0, 0, 0), belly=V(0, 0, 0), chest=V(2, 0, 0), neck=V(-16, 0, 0), head=V(-2, 0, 0), jaw=V(0, 0, 0),
            hind_l=HEEL.copy(), hind_r=sided(HEEL, -1), fore_l=WRIST.copy(), fore_r=sided(WRIST, -1), hind_tilt=V(0, 0, 0), fore_tilt=V(0, 0, 0),
            tail=V(14, 0, 24), curl=V(6, 0, -13), wave=V(0, 0, 0))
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
        turn = lambda a: Euler([math.radians(x) for x in a], 'XYZ').to_matrix().to_4x4()
        about = lambda p, r: Matrix.Translation(p) @ r @ Matrix.Translation(-p)
        place = Matrix.Translation(g["at"]) @ turn(g["heading"]) @ about(V(0, .05, .2), turn(g["roll"]))
        m["hips"] = place @ Matrix.Translation(g["hips"]) @ about(REST["hips"][1], turn(g["hips_turn"]))
        for b in ("belly", "chest", "neck", "head", "jaw"):
            m[b] = m[REST[b][0]] @ about(REST[b][1], turn(g[b]))
        for i in range(7):
            # wave is how far it swings to the side, and where in a swing it is.
            swing = g["wave"].x * math.sin(math.radians(g["wave"].y) - i * .8)
            bend = g["tail"] if i == 0 else g["curl"]
            m[f"tail{i + 1}"] = m[REST[f"tail{i + 1}"][0]] @ about(TAIL[i], turn(bend + V(0, 0, swing)))

        def limb(upper, lower, end, target, towards, tilt):
            a0, b0, c0 = REST[upper][1], REST[lower][1], REST[lower][2]
            a = m[REST[upper][0]] @ a0
            b, c = two_bones(a, place @ target, (b0 - a0).length, (c0 - b0).length, place.to_3x3() @ towards)
            hinge0, hinge = (b0 - a0).cross(c0 - a0), (b - a).cross(c - a)
            for name, p0, q0, p, q in [(upper, a0, b0, a, b), (lower, b0, c0, b, c)]:
                rot = frame_of(q - p, hinge) @ frame_of(q0 - p0, hinge0).transposed()
                m[name] = Matrix.Translation(p) @ rot.to_4x4() @ Matrix.Translation(-p0)
            m[end] = Matrix.Translation(c) @ place.to_3x3().to_4x4() @ turn(tilt) @ Matrix.Translation(-c0)

        for i, (n, s) in enumerate(SIDES):
            k = n.lower()
            # A tilt has one angle for the left paw and one for the right.
            limb("thigh." + n, "shin." + n, "hindpaw." + n, g["hind_" + k], V(s * .45, -1, .1), (g["hind_tilt"][i], 0, 0))
            limb("arm." + n, "forearm." + n, "forepaw." + n, g["fore_" + k], V(s * .5, 1, 0), (g["fore_tilt"][i], 0, 0))
        return m


READY = Pose()


def paw_at(rest, s, dy=0.0, dz=0.0, dx=0.0):
    return sided(rest + V(dx, dy, dz), s)


def stand():
    """Testing the air."""
    for i in range(4):
        a = math.sin(2 * math.pi * i / 4); c = math.cos(2 * math.pi * i / 4)
        yield READY.but(neck=(-20 + 2 * a, 0, 4 * c), head=(-4 + 5 * a, 0, 5 * c), hips=(0, 0, -.018 + .003 * a), wave=(5, 90 * i, 0), chest=(1 - a, 0, 0))


def walk():
    """At a gallop: the hind legs come up past the front ones, and then all of it
    stretches out."""
    for i in range(8):
        a = 2 * math.pi * i / 8
        def paw(rest, s, phase, reach, high):
            lift = max(0, -math.sin(phase))
            return paw_at(rest, s, -reach * math.cos(phase), high * lift + .035 * max(0, -math.cos(phase))), 30 * max(0, -math.cos(phase)) + 45 * lift * math.cos(phase - .6) - 18 * max(0, math.cos(phase)) ** 3
        (hl, thl), (hr, thr) = paw(HEEL, 1, a, .13, .07), paw(HEEL, -1, a - .45, .13, .07)
        (fl, tfl), (fr, tfr) = paw(WRIST, 1, a + math.pi, .12, .08), paw(WRIST, -1, a + math.pi - .45, .12, .08)
        gather = math.cos(a - .2)
        yield READY.but(heading=(0, 0, 4 * math.sin(a)), roll=(0, 5 * math.sin(a + .8), 0), hips=(0, -.02 * gather, .022 - .042 * gather), hips_turn=(-13 * gather + 5 * math.sin(a), 0, 0), belly=(12 * gather, 0, 0), chest=(9 * gather + 2, 0, 0), neck=(-17 - 9 * gather, 0, 0), head=(3 - 9 * gather, 0, 0),
                        jaw=(9, 0, 0), hind_l=hl, hind_r=hr, fore_l=fl, fore_r=fr, hind_tilt=(thl, thr, 0), fore_tilt=(tfl, tfr, 0), tail=(20 + 9 * gather, 0, 22), curl=(5 + 2 * math.sin(a), 0, -12), wave=(12, 45 * i, 0))


COILED = READY.but(at=(.0, .13, 0), heading=(0, 0, 0), hips=(0, .02, -.055), hips_turn=(6, 0, 0), belly=(-3, 0, 0), chest=(6, 0, 0), neck=(-26, 0, 0), head=(-14, 0, 0), jaw=(26, 0, 0),
                   fore_l=paw_at(WRIST, 1, -.05, 0, .02), fore_r=paw_at(WRIST, -1, -.03, 0, .02), hind_l=paw_at(HEEL, 1, -.02, 0, .02), hind_r=paw_at(HEEL, -1, -.02, 0, .02), tail=(24, 0, 22), curl=(7, 0, -14))


def crouch():
    yield READY.to(COILED, .4)
    yield READY.to(COILED, .8)
    yield COILED.but(jaw=(34, 0, 0), wave=(8, 0, 0))
    yield COILED.but(hips=(0, .035, -.065), jaw=(38, 0, 0), wave=(10, 120, 0))
    # Off its front feet as it springs.
    yield COILED.but(at=(0, -.1, .03), hips=(0, 0, -.03), hips_turn=(-20, 0, 0), chest=(-4, 0, 0), neck=(4, 0, 0), head=(12, 0, 0), jaw=(48, 0, 0), fore_l=paw_at(WRIST, 1, -.1, .1), fore_r=paw_at(WRIST, -1, -.07, .07), fore_tilt=(-20, -20, 0))


# In mid-air, most of the way to the viewer, and so higher up and larger.
SPRUNG = COILED.but(at=(0, -1.45, .66), heading=(0, 0, 0), hips=(0, 0, 0), hips_turn=(-20, 0, 0), belly=(-4, 0, 0), chest=(4, 0, 0), neck=(6, 0, 0), head=(0, 0, 0), jaw=(62, 0, 0),
                    fore_l=(.2, -.27, .3), fore_r=(-.19, -.24, .34), fore_tilt=(-55, -60, 0), hind_l=paw_at(HEEL, 1, .2, .1, .07), hind_r=paw_at(HEEL, -1, .17, .06, .07), hind_tilt=(70, 65, 0), tail=(34, 0, 20), curl=(5, 0, -12))


def spring():
    yield SPRUNG
    yield SPRUNG.but(at=(0, -1.3, .52), hips_turn=(-14, 0, 0), neck=(8, 0, -12), head=(10, 0, -16), jaw=(5, 0, 0), fore_l=(.16, -.3, .2), fore_r=(-.15, -.28, .23))
    landed = COILED.but(at=(0, .2, 0), heading=(0, 0, 0), hips=(0, 0, -.03), neck=(-14, 0, 0), head=(-6, 0, 0), jaw=(10, 0, 0), chest=(8, 0, 0))
    yield SPRUNG.to(landed, .7).but(jaw=(14, 0, 0))
    yield landed
    yield landed.to(READY, .4)
    yield landed.to(READY, .8)


def stagger():
    """Knocked onto its side, and up again."""
    down = READY.but(at=(.08, .14, -.055), heading=(0, 0, -44), roll=(0, -78, 0), hips=(0, 0, 0), hips_turn=(-6, 0, 4), belly=(8, 0, 0), chest=(8, 0, 6), neck=(6, 0, 0), head=(6, 0, 8), jaw=(38, 0, 0),
                     fore_l=(.1, -.2, .1), fore_r=(-.08, -.16, .05), hind_l=(.11, .16, .06), hind_r=(-.1, .3, .03), tail=(10, 0, -10), curl=(2, 0, 16))
    yield READY.to(down, .55).but(at=(.07, .12, .02), jaw=(36, 0, 0))
    yield down
    yield down.but(fore_l=(.1, -.12, .04), fore_r=(-.08, -.24, .12), hind_l=(.11, .28, .04), hind_r=(-.1, .14, .08), head=(16, 0, 12), jaw=(20, 0, 0), roll=(0, -66, 0), curl=(4, 0, 6))
    yield down.to(COILED, .72).but(tail=(-4, 0, 6), curl=(4, 0, 10), heading=(0, 0, -44), roll=(0, -14, 0), at=(.03, .16, -.005), head=(16, 0, -14), neck=(4, 0, -10), jaw=(10, 0, 0))
    yield READY.but(hips=(0, 0, -.035), neck=(0, 0, 14), head=(14, 0, 22), jaw=(4, 0, 0))


def fall():
    """Struck down, over onto its back, and still."""
    hit = READY.but(at=(.0, .17, .05), heading=(0, 0, -16), roll=(0, -25, 0), hips_turn=(8, 0, 0), belly=(18, 0, 0), chest=(16, 0, 0), neck=(-30, 0, 0), head=(-22, 0, 10), jaw=(44, 0, 0), fore_l=(.12, -.2, .14), fore_r=(-.1, -.16, .12), hind_l=(.12, .12, .07), hind_r=(-.12, .18, .08), tail=(-30, 0, 10))
    over = READY.but(at=(-.07, .14, -.1), heading=(0, 0, -48), roll=(0, -135, 0), hips_turn=(-4, 0, 0), belly=(10, 0, 0), chest=(8, 0, 0), neck=(-10, 0, 0), head=(-8, 0, 0), jaw=(36, 0, 0), fore_l=(.09, -.14, .05), fore_r=(-.09, -.18, .06), hind_l=(.12, .12, .05), hind_r=(-.12, .16, .04),
                     hind_tilt=(30, 40, 0), fore_tilt=(40, 40, 0), tail=(-20, 0, 8), curl=(-4, 0, 22))
    limp = READY.but(at=(-.05, .15, -.085), heading=(0, 0, -62), roll=(0, -96, 0), hips_turn=(-5, 0, 0), belly=(6, 0, 0), chest=(6, 0, 0), neck=(-10, 0, 0), head=(-4, 0, 6), jaw=(24, 0, 0), fore_l=(.075, -.17, .07), fore_r=(-.06, -.13, .06), hind_l=(.1, .2, .04), hind_r=(-.08, .13, .06),
                     hind_tilt=(35, 45, 0), fore_tilt=(45, 50, 0), tail=(4, 0, -4), curl=(-1, 0, 19))
    yield READY.to(hit, .5).but(jaw=(30, 0, 0))
    yield hit
    yield hit.to(over, .5).but(at=(-.02, .14, .03))
    yield over
    yield over.but(hind_l=(.12, .2, .02), fore_l=(.09, -.2, .02), roll=(0, -122, 0), at=(-.07, .14, -.045))
    yield over.to(limp, .6)
    yield limp.but(jaw=(30, 0, 0), hind_l=(.1, .18, .05), head=(-8, 0, 6))
    yield limp


# Blood under it, as shares of the full pool, for each frame of the fall.
POOL = [0, 0, 0, 0, 0, .6, .85, 1]


def animate(scene, b, rig):
    scene.timeline_markers.clear()
    frame = 1
    for (name, count), poses in zip(MOTIONS, [stand, walk, crouch, spring, stagger, fall]):
        scene.timeline_markers.new(name, frame=frame)
        made = list(poses())
        assert len(made) == count, name
        for i, p in enumerate(made):
            studio.key_pose(rig, BONES, p.matrices(), frame + i)
        frame += count
    scene.frame_start, scene.frame_end = 1, frame - 1
    blood = b.mesh("Blood", [ellipsoid(V(0, 0, 0), (.27, .17, .006)), ellipsoid(V(-.2, -.03, 0), (.12, .09, .006)), ellipsoid(V(.16, .05, 0), (.15, .1, .006))], "Blood")
    blood.location = V(-.1, .08, 0)
    first = frame - len(POOL)
    for f, share in [(1, 0)] + [(first + i, s) for i, s in enumerate(POOL)]:
        blood.scale = (max(.01, share), max(.01, share), 1)
        blood.hide_render = blood.hide_viewport = share == 0
        for path in ("scale", "hide_render", "hide_viewport"):
            blood.keyframe_insert(path, frame=f)
    # The light goes out of its eyes.
    glow = next(n for n in b.materials["Eye"].node_tree.nodes if n.type == 'BSDF_PRINCIPLED').inputs['Emission Strength']
    lit = glow.default_value
    for f, share in [(1, 1), (frame - 5, 1), (frame - 4, .3), (frame - 3, 0), (frame - 1, 0)]:
        glow.default_value = lit * share
        glow.keyframe_insert("default_value", frame=f)


# Scene -----------------------------------------------------------------------

SPAN = 1.25         # metres across and up a frame; the game's billboard is as big
FRAME = 128         # and pixels
EYE = V(0, -4.7, 2.27)  # looking down a little, as one does at a rat
LOOK = V(0, 0, .555)


def build():
    scene = studio.new_scene("Giant rat")
    b = studio.Builder(scene, make_materials())
    parts = build_parts(b)
    rig = studio.build_rig(scene, "Rat rig", BONES, parts)
    animate(scene, b, rig)
    studio.light_and_camera(scene, SPAN, FRAME, EYE, look=LOOK)
    scene.frame_set(1)
    return scene


if __name__ == "__main__":
    studio.main(build, RAMPS)
