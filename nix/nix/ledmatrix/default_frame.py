"""What the LED Matrix shows. ledmatrixd runs $XDG_CONFIG_HOME/ledmatrix/frame.py (usually
~/.config/ledmatrix/frame.py) and, while there is none, this file, which cross-fades between
the animations of the firmware's examples/animate.py. Copy this file there as a starting
point; the daemon picks up every save, and removing the file brings these back.

The daemon calls `frame(t)` FPS times a second (30 if this file sets no FPS), `t` being
seconds (a float) since the daemon started, which keeps counting across reloads. It draws
what `frame` returns: 34 rows (top to bottom) of 9 numbers (left to right), each from 0.0
(off) to 1.0 (full) in perceived lightness, so 0.5 looks half as bright as 1.0. Values
outside that range are clamped. When the result is the same image as the last one, nothing
is sent.

`animate` is importable from a frame file: `animate.ANIMATIONS` maps each name to a
function of `t` returning one flat list of 306 values, row after row, and its helpers
(`canvas`, `paint`, `coverage`, `smoothstep`, ...) draw on such lists. `animate.show(every,
rng, names)` returns one such function that switches between the named animations.

This is ordinary Python run by the daemon, with its full access; `psutil` is importable.
`frame` runs on the daemon's draw loop, so it should return quickly: for a CPU meter use
`psutil.cpu_percent(interval=None)`, not a blocking interval, and set FPS low.
When the file changes the daemon loads it and calls `frame` once; if that fails, it keeps
drawing with the last version that worked. If a later call raises or returns the wrong
shape, the last image stays up. Either error is logged (`journalctl --user -u ledmatrixd`).
"""

import random

import animate

FPS = 30
SWITCH_EVERY = 60.0

rotation = animate.show(SWITCH_EVERY, random.Random())
loaded_at: float | None = None


def frame(t: float) -> list[list[float]]:
    global loaded_at
    if loaded_at is None:
        loaded_at = t
    img = rotation(t - loaded_at)
    return [img[y * animate.WIDTH : (y + 1) * animate.WIDTH] for y in range(animate.HEIGHT)]
