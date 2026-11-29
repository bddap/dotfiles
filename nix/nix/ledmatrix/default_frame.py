"""What the LED Matrix shows. ledmatrixd runs $XDG_CONFIG_HOME/ledmatrix/frame.py (usually
~/.config/ledmatrix/frame.py) and, while there is none, these default animations. Copy this
file there as a starting point; the daemon picks up every save, and removing the file
brings these back.

The daemon calls `frame(t)` FPS times a second (30 if this file sets no FPS), `t` being
seconds (a float) since the daemon started, which keeps counting across reloads. It draws
what `frame` returns: 34 rows (top to bottom) of 9 numbers (left to right), each from 0.0
(off) to 1.0 (full) in perceived lightness, so 0.5 looks half as bright as 1.0. Values
outside that range are clamped. When the result is the same image as the last one, nothing
is sent. The helpers below work on one flat list of 306 values, row after row, which
`frame` cuts into rows at the end.

This is ordinary Python run by the daemon, with its full access; `psutil` is importable.
`frame` runs on the daemon's draw loop, so it should return quickly: for a CPU meter use
`psutil.cpu_percent(interval=None)`, not a blocking interval, and set FPS low.
When the file changes the daemon loads it and calls `frame` once; if that fails, or a
later call raises or returns the wrong shape, it keeps drawing with the last version that
worked and logs the error (`journalctl --user -u ledmatrixd`).
"""

import math
import random
from collections.abc import Callable

FPS = 30
WIDTH, HEIGHT = 9, 34
SWITCH_EVERY = 60.0
FADE = 4.0

Flat = list[float]


def smoothstep(a, b, x):
    x = min(max((x - a) / (b - a), 0.0), 1.0)
    return x * x * (3 - 2 * x)


def coverage(distance, soft=0.6):
    return min(max(0.5 - distance / (2 * soft), 0.0), 1.0)


def segment_distance(px, py, ax, ay, bx, by):
    dx, dy = bx - ax, by - ay
    h = min(max(((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy), 0.0), 1.0)
    return math.hypot(px - ax - dx * h, py - ay - dy * h)


def hash01(*keys):
    return random.Random(repr(keys)).random()


def canvas():
    return [0.0] * (WIDTH * HEIGHT)


def paint(img, shade):
    """`shade(x, y)` returns (lightness, coverage) at a pixel centre; layers paint in order."""
    for y in range(HEIGHT):
        for x in range(WIDTH):
            value, alpha = shade(x, y)
            if alpha > 0:
                i = x + WIDTH * y
                img[i] += (value - img[i]) * alpha


def wind(t):
    return (
        0.55
        + 0.30 * math.sin(t * 2 * math.pi / 13.0)
        + 0.15 * math.sin(t * 2 * math.pi / 7.3 + 1.1)
        + 0.10 * math.sin(t * 2 * math.pi / 4.1 + 2.3)
    )


TREE_BASE = (4.0, 33.6)
TREE_HEIGHT = 15.0
CLUMPS = [
    (4.2, 4.0, 2.0),
    (2.2, 7.2, 2.1),
    (6.0, 7.0, 2.1),
    (4.1, 9.8, 2.2),
    (1.2, 11.4, 1.9),
    (7.1, 11.6, 1.9),
    (2.8, 14.6, 2.1),
    (5.6, 15.0, 2.1),
]
BRANCHES = [(0.55, 1.6, 11.6), (0.62, 6.6, 12.0), (0.75, 3.0, 14.0)]


def tree(t):
    img = canvas()
    bend = 2.0 * (wind(t) - 0.3)
    bx, by = TREE_BASE

    def trunk_point(s):
        return bx + bend * s * s, by - TREE_HEIGHT * s

    def sway(y):
        lift = min(max((by - y) / TREE_HEIGHT, 0.0), 1.2)
        return bend * lift * lift - 0.3

    paint(img, lambda x, y: (0.16, coverage(32.5 - y)))

    limbs = [(trunk_point(k / 8), trunk_point((k + 1) / 8), 1.15 - 0.6 * k / 8) for k in range(8)]
    for s, tx, ty in BRANCHES:
        limbs.append((trunk_point(s), (tx + sway(ty), ty), 0.45))

    def wood(x, y):
        d = min(segment_distance(x, y, *a, *b) - w for a, b, w in limbs)
        return 0.34, coverage(d)

    paint(img, wood)

    for k, (cx, cy, r) in enumerate(CLUMPS):
        flutter = 0.25 * math.sin(t * 2 * math.pi / (2.7 + 0.41 * k) + 1.7 * k)
        cx += sway(cy) + flutter

        def clump(x, y, cx=cx, cy=cy, r=r, k=k):
            nx, ny = (x - cx) / r, (y - cy) / r
            rustle = 0.06 * math.sin(1.1 * x + 1.7 * y + k + t * 2 * math.pi / 3.3)
            light = max(0.0, 1.0 - math.hypot(nx + 0.3, ny + 0.45) / 1.8)
            return 0.40 + 0.5 * light + rustle, coverage(math.hypot(x - cx, y - cy) - r)

        paint(img, clump)

    for k in range(int(t / 6.0) - 2, int(t / 6.0) + 1):
        born = k * 6.0 + 4.0 * hash01("leaf", k)
        age = t - born
        if not 0 <= age < 9 or hash01("skip", k) < 0.35:
            continue
        start_x = 1.5 + 5.0 * hash01("x", k)
        start_y = 7.0 + 8.0 * hash01("y", k)
        lx = start_x + 1.3 * age + 0.5 * math.sin(age * 1.4)
        ly = start_y + 1.6 * age - 0.06 * age * age + 0.4 * math.sin(age * 2.1)
        fade = smoothstep(0, 1.2, age) * (1 - smoothstep(7, 9, age))
        paint(img, lambda x, y: (0.85, fade * coverage(math.hypot(x - lx, y - ly) - 0.45)))
    return img


BULB = (4.0, 28.0, 4.4)
NECK = (2.75, 5.25, 19.0)
LIQUID_TOP = 25.0


def flask_distance(x, y):
    cx, cy, r = BULB
    left, right, top = NECK
    bulb = math.hypot(x - cx, y - cy) - r
    neck = max(left - x, x - right, top - y, y - cy)
    return min(bulb, neck)


def potion(t):
    img = canvas()
    cx, cy, _ = BULB
    top = NECK[2]

    tilt = 0.18 * math.sin(t * 2 * math.pi / 6.5)
    swell = 0.25 * math.sin(t * 2 * math.pi / 9.0 + 0.7)

    def level(x):
        return LIQUID_TOP + swell + tilt * (x - cx)

    def liquid(x, y):
        inside = flask_distance(x, y) + 0.55
        depth = y - level(x)
        glow = 0.36 + 0.06 * math.sin(0.7 * y - t * 2 * math.pi / 5.0) + 0.22 * smoothstep(1.4, 0.2, depth)
        return glow, coverage(max(inside, -depth))

    paint(img, liquid)

    for k in range(int(t / 0.9) - 8, int(t / 0.9) + 1):
        born = k * 0.9 + 0.6 * hash01("bubble", k)
        speed = 1.2 + 0.9 * hash01("speed", k)
        start_x = cx + 2.6 * (hash01("x", k) - 0.5) * 2
        start_y = cy + 2.8
        age = t - born
        by = start_y - speed * age
        surface = level(start_x)
        if age < 0 or by < surface - 0.6:
            continue
        bx = start_x + 0.35 * math.sin(age * 2.2 + 6 * hash01("phase", k)) - (start_x - cx) * 0.12 * age
        radius = 0.42 + 0.14 * min(age, 3)
        alpha = smoothstep(0, 0.6, age) * smoothstep(surface - 0.6, surface + 0.5, by)
        paint(img, lambda x, y: (1.0, alpha * coverage(math.hypot(x - bx, y - by) - radius)))

    def glass(x, y):
        return 0.30, coverage(abs(flask_distance(x, y)) - 0.32)

    paint(img, glass)

    def lip(x, y):
        return 0.5, coverage(max(abs(x - cx) - 1.9, abs(y - top) - 0.5))

    paint(img, lip)

    for k in range(int(t / 2.3) - 6, int(t / 2.3) + 1):
        born = k * 2.3 + 1.0 * hash01("float", k)
        age = t - born
        life = 6.0 + 4.0 * hash01("life", k)
        if not 0 <= age < life:
            continue
        fy = top - 0.6 - 1.7 * age
        fx = cx + 0.8 * math.sin(age * 0.9 + 6 * hash01("sway", k)) + 0.3 * age * (hash01("lean", k) - 0.5)
        radius = 0.55 + 0.05 * age
        pop = 1 - smoothstep(life - 0.8, life, age)
        alpha = smoothstep(0, 1.0, age) * pop
        paint(img, lambda x, y: (0.8, alpha * coverage(math.hypot(x - fx, y - fy) - radius)))
    return img


ANIMATIONS: dict[str, Callable[[float], Flat]] = {"tree": tree, "potion": potion}

rng = random.Random()
current = rng.choice(sorted(ANIMATIONS))
previous: str | None = None
switched: float | None = None


def frame(t: float) -> list[list[float]]:
    global current, previous, switched
    if switched is None:
        switched = t
    if t - switched >= SWITCH_EVERY:
        previous, current = current, rng.choice([n for n in ANIMATIONS if n != current])
        switched = t
    img = ANIMATIONS[current](t)
    mix = smoothstep(0, FADE, t - switched)
    if previous is not None and mix < 1:
        old = ANIMATIONS[previous](t)
        img = [a + (b - a) * mix for a, b in zip(old, img)]
    return [img[y * WIDTH : (y + 1) * WIDTH] for y in range(HEIGHT)]
