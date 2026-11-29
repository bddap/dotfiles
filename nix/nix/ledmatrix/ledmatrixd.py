#!/usr/bin/env python3
import contextlib
import math
import os
import runpy
import signal
import sys
import time
import traceback
from collections.abc import Callable, Sequence
from pathlib import Path
from types import FrameType
from typing import Any

import ledmatrix

FPS = ledmatrix.FPS
RECONNECT_EVERY = 1.0
WAKE_EVERY = 0.25
DEFAULT_FRAME = Path(__file__).resolve().with_name("default_frame.py")

Frame = Callable[[float], Sequence[Sequence[float]]]


def log(message: str) -> None:
    print(message, file=sys.stderr, flush=True)


def frame_path() -> Path:
    config = os.environ.get("XDG_CONFIG_HOME") or os.path.expanduser("~/.config")
    return Path(config) / "ledmatrix" / "frame.py"


class FrameFile:
    def __init__(self, path: Path) -> None:
        self.path = path
        self.stamp: tuple[str, int, int, int] | None = None
        self.frame: Frame | None = None
        self.fps = float(FPS)
        self.last_error: tuple[object, ...] | None = None

    def report(self, what: str) -> None:
        """Once per reload and place raised, so a failure every frame or every other frame
        does not flood the journal."""
        kind, _, tb = sys.exc_info()
        where = traceback.extract_tb(tb)[-1] if tb else None
        key = (kind, where and where.filename, where and where.lineno)
        if key != self.last_error:
            log(f"{what}:\n{traceback.format_exc().rstrip()}")
            self.last_error = key

    def poll(self, t: float) -> bool:
        try:
            path = self.path
            st = os.stat(path)
        except OSError:
            path = DEFAULT_FRAME
            st = os.stat(path)
        stamp = (str(path), st.st_mtime_ns, st.st_size, st.st_ino)
        if stamp == self.stamp:
            return False
        self.stamp = stamp
        self.last_error = None
        if path == DEFAULT_FRAME:
            log(f"no {self.path}; drawing the default animations from {DEFAULT_FRAME}, a starting point to copy there")
        try:
            namespace: dict[str, Any] = runpy.run_path(str(path), run_name="ledmatrix_frame")
            frame = namespace.get("frame")
            if not callable(frame):
                raise TypeError(f"{path} defines no function frame(t)")
            fps = float(namespace.get("FPS", FPS))
            if not (fps > 0 and math.isfinite(fps)):
                raise ValueError(f"FPS must be a number above 0, not {fps}")
            ledmatrix.to_codes(frame(t))
        except (Exception, SystemExit):
            self.report(f"{path} failed; keeping the last good function")
            return False
        self.frame, self.fps, self.last_error = frame, fps, None
        log(f"loaded {path}")
        return True

    def codes(self, t: float) -> list[int] | None:
        if self.frame is None:
            return None
        try:
            return ledmatrix.to_codes(self.frame(t))
        except (Exception, SystemExit):
            self.report("frame() failed; showing its last image")
            return None


def run(
    source: FrameFile,
    discover: Callable[[], list[tuple[str, ledmatrix.Transport]]],
    stopped: Callable[[], bool],
) -> None:
    panel: ledmatrix.Link | None = None
    shown: list[int] | None = None
    next_try = 0.0
    last_problems: list[str] | None = None
    start = due = time.monotonic()
    while not stopped():
        now = time.monotonic()
        if panel is not None and not panel.present():
            log(f"lost the LED Matrix at {panel.path}")
            panel.close()
            panel = None
        if panel is None and now >= next_try:
            next_try = now + RECONNECT_EVERY
            panel, problems = ledmatrix.connect(discover())
            if panel is not None:
                log(f"drawing on {panel.path} over {panel.transport.name}")
                shown, last_problems, due = None, None, now
            elif problems != last_problems:
                log("waiting for the LED Matrix (USB 32ac:0020)" + "".join(f"\n  {p}" for p in problems))
                last_problems = problems
        if source.poll(now - start):
            due = now
        if now >= due and panel is not None:
            codes = source.codes(now - start)
            if codes is not None and codes != shown:
                try:
                    panel.draw(codes)
                    shown = codes
                except OSError as e:
                    log(f"lost the LED Matrix at {panel.path}: {e.strerror}")
                    panel.close()
                    panel = None
        if now >= due:
            due = max(due + 1 / source.fps, now)
        time.sleep(max(0.0, min(due, now + WAKE_EVERY) - time.monotonic()))
    if panel is not None:
        with contextlib.suppress(OSError):
            panel.draw([0] * (ledmatrix.WIDTH * ledmatrix.HEIGHT))
        panel.close()


def main() -> None:
    stop: list[int] = []

    def on_signal(signum: int, _: FrameType | None) -> None:
        stop.append(signum)

    for sig in (signal.SIGINT, signal.SIGTERM):
        signal.signal(sig, on_signal)
    run(FrameFile(frame_path()), ledmatrix.candidates, lambda: bool(stop))


if __name__ == "__main__":
    main()
