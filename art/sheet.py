"""Renders a scene's timeline into a sheet of sprites in the game's palette.

The sheet is a TGA with a colour map and run-length coding, which most image
editors open, and which the game can read in a few lines. Each motion has a row.
Colour 0 is see-through.
"""
import os
import re
import tempfile

import bpy
import numpy as np

PALETTE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "src", "Daggerhask", "Palette.hs")

# How many times as big to render, for finer edges.
OVER = 3

# Ramps that the skeleton may use, and what each costs besides being unlike the
# colour wanted; this keeps bone from being speckled with other ramps.
RAMPS = {"Bone": 0, "Stone": 60, "Grey": 60, "Brown": 60, "Tan": 260}


def palette():
    """The game's colours, worked out from its source as it does itself."""
    source = open(PALETTE).read()
    names = re.search(r"data Ramp\s*=(.*?)deriving", source, re.S).group(1).replace("|", " ").split()
    keys = {n: [tuple(map(int, c.split(","))) for c in re.findall(r"\(([\d, ]+)\)", row)]
            for n, row in re.findall(r"^  (\w+)\s*-> \((\(.*\))\)$", source, re.M)}
    out = []
    for n in names:
        dark, middle, light = (np.array(c, float) for c in keys[n])
        for i in range(16):
            t = i / 15
            c = dark + (middle - dark) * t * 2 if t < .5 else middle + (light - middle) * (t * 2 - 1)
            out.append(np.round(c))
    return names, np.array(out)


def to_linear(c):
    return np.where(c <= .04045, c / 12.92, ((c + .055) / 1.055) ** 2.4)


def to_srgb(c):
    return np.where(c <= .0031308, c * 12.92, 1.055 * np.maximum(c, 1e-9) ** (1 / 2.4) - .055)


def quantise(rgba, names, colours):
    """Shrink a render, whose colours are sRGB, to palette indices."""
    h, w = (n // OVER for n in rgba.shape[:2])
    blocks = rgba.reshape(h, OVER, w, OVER, 4)
    cover = blocks[..., 3].mean((1, 3))
    light = (to_linear(blocks[..., :3]) * blocks[..., 3:]).sum((1, 3)) / np.maximum(blocks[..., 3:].sum((1, 3)), 1e-6)
    want = to_srgb(np.clip(light, 0, 1))
    # A little more contrast, as there are few pixels to tell shapes by.
    want = np.clip(want + .14 * (want - .5) * (1 - np.abs(2 * want - 1)) * 2, 0, 1) * 255
    allowed = [names.index(r) * 16 + s for r in RAMPS for s in range(16) if names.index(r) * 16 + s > 0]
    cost = np.array([RAMPS[names[i // 16]] for i in allowed])
    far = ((want[:, :, None, :] - colours[allowed][None, None]) ** 2 * (3, 4, 2)).sum(-1) + cost
    return np.where(cover >= .42, np.array(allowed)[far.argmin(-1)], 0).astype(np.uint8)


def runs(row):
    """Run-length coding as TGA has it: packets of up to 128, high bit for a repeat."""
    out, i = bytearray(), 0
    while i < len(row):
        n = 1
        while i + n < len(row) and n < 128 and row[i + n] == row[i]:
            n += 1
        if n > 1:
            out += bytes((127 + n, row[i]))
        else:
            while i + n < len(row) and n < 128 and (i + n + 1 >= len(row) or row[i + n] != row[i + n + 1]):
                n += 1
            out += bytes((n - 1,)) + bytes(row[i:i + n])
        i += n
    return out


def write_tga(path, image, colours):
    h, w = image.shape
    head = bytes((0, 1, 9, 0, 0, 0, 1, 24, 0, 0, 0, 0, w & 255, w >> 8, h & 255, h >> 8, 8, 0x20))
    # The first colour is never seen in the game; magenta makes that plain.
    table = np.vstack([[(255, 0, 255)], colours[1:]]).astype(np.uint8)[:, ::-1]
    with open(path, "wb") as f:
        f.write(head + table.tobytes() + b"".join(bytes(runs(row)) for row in image.tolist()))


def render_frame(scene, frame):
    """A frame as sRGB with alpha, top row first."""
    scene.frame_set(frame)
    with tempfile.TemporaryDirectory() as d:
        scene.render.filepath = os.path.join(d, "f.png")
        bpy.ops.render.render(write_still=True, scene=scene.name)
        img = bpy.data.images.load(scene.render.filepath)
        px = np.empty(img.size[0] * img.size[1] * 4, np.float32)
        img.pixels.foreach_get(px)
        px = px.reshape(img.size[1], img.size[0], 4)[::-1].astype(float)
        bpy.data.images.remove(img)
    return px


def render(scene, counts, path):
    """Render every frame, with each of the counts of frames on its own row."""
    names, colours = palette()
    size, was = scene.render.resolution_x, scene.render.resolution_percentage
    now, path0 = scene.frame_current, scene.render.filepath
    scene.render.resolution_percentage = 100 * OVER
    image = np.zeros((len(counts) * size, max(counts) * size), np.uint8)
    frame = scene.frame_start
    for row, count in enumerate(counts):
        for i in range(count):
            image[row * size:(row + 1) * size, i * size:(i + 1) * size] = quantise(render_frame(scene, frame), names, colours)
            frame += 1
    scene.render.resolution_percentage, scene.render.filepath = was, path0
    scene.frame_set(now)
    write_tga(path, image, colours)
    return image
