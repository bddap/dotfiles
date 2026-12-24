import fcntl
import os
import termios
import tty
from collections.abc import Callable, Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import animate

WIDTH: int = animate.WIDTH
HEIGHT: int = animate.HEIGHT
FPS: int = animate.FPS
FIRMWARE = tuple(int(part) for part in "@firmware_version@".split("."))
STOCK_BOOTLOADER_RESET = b"\x32\xac\x02\x00"


def to_codes(image: Sequence[Sequence[float]]) -> list[int]:
    if len(image) != HEIGHT or any(len(row) != WIDTH for row in image):
        shape = f"{len(image)} rows of {sorted({len(row) for row in image})}"
        raise ValueError(f"expected {HEIGHT} rows of {WIDTH} values, got {shape}")
    return list(animate.to_codes([float(v) for row in image for v in row]))


def firmware_of(path: str, sysfs: str = "/sys") -> tuple[int, int, int] | None:
    """The module's bcdDevice, which the firmware sets from its version: readable without
    opening the port, where a MIDI reply would need the input side a MIDI bridge holds."""
    rdev = os.stat(path).st_rdev
    device = Path(os.path.realpath(f"{sysfs}/dev/char/{os.major(rdev)}:{os.minor(rdev)}"))
    usb = next((p for p in (device, *device.parents) if (p / "idVendor").exists()), None)
    try:
        bcd = int((usb / "bcdDevice").read_text(), 16) if usb else None
    except (OSError, ValueError):
        return None
    return None if bcd is None else (bcd >> 8, (bcd >> 4) & 0xF, bcd & 0xF)


def write_all(fd: int, data: bytes) -> None:
    while data:
        data = data[os.write(fd, data) :]


def open_midi(path: str) -> int:
    """Non-blocking open, so a port another program holds fails as busy instead of waiting
    for it."""
    fd = os.open(path, os.O_WRONLY | os.O_NONBLOCK | os.O_CLOEXEC)
    fcntl.fcntl(fd, fcntl.F_SETFL, fcntl.fcntl(fd, fcntl.F_GETFL) & ~os.O_NONBLOCK)
    return fd


def open_serial(path: str) -> int:
    fd = os.open(path, os.O_RDWR | os.O_NOCTTY | os.O_CLOEXEC)
    try:
        tty.setraw(fd)
        if animate.speaks_this_firmware(fd):
            return fd
        problem = "no answer to get-version (stock firmware?)"
    except (OSError, termios.error) as e:
        problem = f"cannot set up {path}: {e}"
    os.close(fd)
    raise OSError(problem)


@dataclass(frozen=True)
class Transport:
    name: str
    upstream: Any
    open: Callable[[str], int]


MIDI = Transport("midi", animate.MIDI, open_midi)
SERIAL = Transport("serial", animate.SERIAL, open_serial)


class Link:
    def __init__(self, path: str, transport: Transport) -> None:
        self.path = path
        self.transport = transport
        found = firmware_of(path)
        if found is not None and found < FIRMWARE:
            have, want = (".".join(map(str, v)) for v in (found, FIRMWARE))
            raise OSError(f"firmware {have} is older than the {want} this draws for; run ledmatrix-flash")
        self.fd = transport.open(path)
        st = os.fstat(self.fd)
        self.node = st.st_ino, st.st_rdev

    def draw(self, codes: Sequence[int]) -> None:
        write_all(self.fd, bytes(self.transport.upstream.frame(animate.draw_command(codes))))

    def present(self) -> bool:
        """An unplugged module's node goes away, and a replugged one is a new node."""
        try:
            st = os.stat(self.path)
        except OSError:
            return False
        return (st.st_ino, st.st_rdev) == self.node

    def close(self) -> None:
        os.close(self.fd)


def ports(transport: Transport, sysfs: str = "/sys") -> list[str]:
    return list(animate.find_ports(transport.upstream, sysfs))


def candidates(sysfs: str = "/sys") -> list[tuple[str, Transport]]:
    """MIDI first: the active session's user may open the raw MIDI node, while the serial
    port is its group's. The stock firmware has no MIDI port, so finding one identifies
    this firmware."""
    return [(path, t) for t in (MIDI, SERIAL) for path in ports(t, sysfs)]


def connect(found: Sequence[tuple[str, Transport]]) -> tuple[Link | None, list[str]]:
    problems: list[str] = []
    for path, transport in found:
        try:
            return Link(path, transport), problems
        except OSError as e:
            problems.append(f"{path}: {e.strerror or e}")
    return None, problems
