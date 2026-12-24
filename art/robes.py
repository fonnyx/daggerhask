"""Robes and hoods, and how they sink to the floor when nobody is left in them. For
creatures with the bones of the skeleton warrior, though they need not show.
"""
import math

import bpy
import numpy as np
from mathutils import Matrix

from skeleton import ELBOW, FIST, SHOULDER, WRIST
from studio import V, frame_of, sided, turned

# How wide, how deep and how far back the robe is at some heights, and how deep
# its folds are there.
CUT = [(1.53, .072, .07, .015, 0), (1.49, .12, .085, .018, 0), (1.44, .185, .115, .02, .01), (1.36, .19, .13, .015, .02), (1.2, .158, .122, .012, .03), (1.06, .142, .115, .01, .03),
       (.92, .175, .15, .01, .05), (.6, .225, .2, .015, .08), (.3, .262, .235, .02, .1), (.02, .30, .27, .03, .12)]


def robe_at(a, z, lift=0.0, cut=CUT):
    """A point of the robe: a is the angle round from the front, to the viewer's right."""
    zs = [c[0] for c in cut][::-1]
    wide, deep, back, fold = [np.interp(z, zs, [c[i] for c in cut][::-1]) for i in range(1, 5)]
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


def sleeve(n, s, rng, end=1.72, wide=.125, rag=.1):
    """A sleeve for side n, wide at the wrist and in rags. end is how far down the arm
    it goes, with 1 for the elbow and 2 for the wrist. Returns the angles round it,
    rows of points, and how to weigh them."""
    S, E, W = [sided(p, s) for p in (SHOULDER, ELBOW, WRIST)]
    def along(t):
        return S.lerp(E, t) if t < 1 else E.lerp(W, t - 1)
    turns = [math.pi * (2 * k / 36 - 1) for k in range(37)]
    ragged = [rng.uniform(-rag, rag) + (.16 if math.cos(a) < 0 else 0) for a in turns[:-1]]
    ragged.append(ragged[0])
    rows = []
    for t in np.linspace(-.2, end, 26):
        r = np.interp(t, [-.2, -.12, 0, .5, 1, 1.35, end], [.015, .055, .078, .07, .072, .072 + (wide - .072) * 20 / 53, wide])
        row = []
        for k, a in enumerate(turns):
            fold = 1 + .06 * math.sin(5 * a + 3 * t) * smooth(t, .2, 1.2)
            q = along(t + ragged[k] * float(smooth(t, 1.2, end)))
            row.append(q + V(r * fold * math.sin(a), -r * 1.12 * fold * math.cos(a), 0))
        rows.append(row)
    def weigh(points):
        z = np.array(points)[:, 2]
        upper, body = smooth(z, E.z - .07, E.z + .07), .35 * smooth(z, S.z - .06, S.z + .05)
        return {"forearm." + n: 1 - upper, "upperarm." + n: upper * (1 - body), "chest": upper * body}
    return turns, rows, weigh


# How they fall ---------------------------------------------------------------

def set_down(bone, pivot, at, turn):
    """A bone with a point of it put somewhere, and turned some degrees."""
    return Matrix.Translation(at) @ turned(turn) @ Matrix.Translation(-pivot)


def staff_at(at, up, back=V(0, -.3, 1)):
    """A staff with the middle of its grip somewhere, pointing some way, and with what is
    behind it turned towards back."""
    return Matrix.Translation(at) @ frame_of(V(*up), back).to_4x4() @ frame_of(V(0, -1, 0), V(0, 0, 1)).transposed().to_4x4() @ Matrix.Translation(-FIST)


def sink(scene, cloth, first, heights, back):
    """Give the robes a floor to lie on. For each frame of the fall there are
    copies of them as they are posed, with what is below the floor spread over it. heights has how much is left of
    the height of them in each, and back is how far off they end up."""
    for k, height in enumerate(heights):
        scene.frame_set(first + k)
        graph = bpy.context.evaluated_depsgraph_get()
        for ob in cloth:
            me = bpy.data.meshes.new_from_object(ob.evaluated_get(graph))
            p = np.array([v.co for v in me.vertices])
            top = p[:, 2] * height
            deep = np.maximum(0, .03 - top)
            out = p[:, :2] - (0, back if k > 2 else .2)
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


# Hoods -----------------------------------------------------------------------

def hood(lift=0.0, peak=.05, wide=.142, tall=.175, front=-.125, back=.17, middle=1.7):
    """A hood round a head, open to the front. Its rows go from the brim to the back,
    each from below one cheek up and over to the other."""
    rows = []
    for t in np.linspace(0, 1, 18):
        r = (1 - t ** 3.2) ** .5
        row = []
        for a in np.linspace(-2.5, 2.5, 45):
            fold = 1 + .035 * math.sin(7 * a + 5 * t) * t
            x, z = (wide * r * fold + lift) * math.sin(a), middle + (tall * r * fold + lift) * math.cos(a)
            row.append(V(x, front + (back - front) * t - peak * max(0, math.cos(a)) * (1 - t) + .05 * (1 - t) * max(0, -math.cos(a)), z))
        rows.append(row)
    return rows


def cape(a, t, lift=0.0, long=.24, point=0.0):
    """A place on a cape over the shoulders: a is the angle round from the front, and
    t how far down it is."""
    z = 1.565 - (long + point * abs(math.sin(4 * a))) * t ** 1.3
    return V((.085 + .205 * t ** .7 + lift) * math.sin(a), .02 - (.085 + .115 * t ** .75 + lift) * math.cos(a), z)


def weigh_cape(points):
    """It hangs from the chest, but lifts with the arms."""
    p = np.array(points)
    out = {"chest": np.ones(len(p))}
    for n, s in (("L", 1), ("R", -1)):
        out["upperarm." + n] = .5 * smooth(p[:, 0] * s, .13, .27)
        out["chest"] = out["chest"] - out["upperarm." + n]
    return out
