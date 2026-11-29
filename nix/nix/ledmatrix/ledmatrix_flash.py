#!/usr/bin/env python3
import argparse
import contextlib
import grp
import os
import re
import subprocess
import sys
import time
import tty
from collections.abc import Callable
from pathlib import Path
from typing import TypeVar

import ledmatrix

UF2 = Path("@uf2@")
BOOT_DRIVE = Path("/dev/disk/by-label/RPI-RP2")
HARDWARE_SWITCH = (
    "The bootloader can also be entered by hand, with no privilege: take the module out, "
    "set its DIP switch 2 to ON, put it back and run this again; afterwards set the switch "
    "back to OFF and reinsert the module."
)


T = TypeVar("T")


def wait_for(found: Callable[[], T], seconds: float) -> T:
    deadline = time.monotonic() + seconds
    while True:
        value = found()
        if value or time.monotonic() >= deadline:
            return value
        time.sleep(0.25)


def reboot_to_bootloader(path: str) -> None:
    try:
        fd = os.open(path, os.O_RDWR | os.O_NOCTTY | os.O_CLOEXEC)
    except PermissionError:
        st = os.stat(path)
        sys.exit(
            f"rebooting the module into its bootloader needs write access to {path} "
            f"(group {grp.getgrgid(st.st_gid).gr_name}, mode {st.st_mode & 0o777:o}): "
            f"join that group and log in again. {HARDWARE_SWITCH}"
        )
    try:
        tty.setraw(fd)
        ledmatrix.write_all(fd, ledmatrix.STOCK_BOOTLOADER_RESET)
    finally:
        os.close(fd)


def mountpoint(device: Path) -> Path | None:
    real = os.path.realpath(device)
    for line in Path("/proc/self/mounts").read_text().splitlines():
        source, target = line.split()[:2]
        if os.path.realpath(source) == real:
            return Path(re.sub(r"\\([0-7]{3})", lambda m: chr(int(m[1], 8)), target))
    return None


def mount(device: Path) -> Path:
    mounted = wait_for(lambda: mountpoint(device), 5)
    if mounted is not None:
        return mounted
    try:
        result = subprocess.run(
            ["udisksctl", "mount", "--no-user-interaction", "-b", str(device)],
            capture_output=True,
            text=True,
        )
        why = result.stderr.strip() or "udisksctl failed"
    except FileNotFoundError:
        why = "udisksctl is not installed"
    mounted = mountpoint(device)
    if mounted is None:
        sys.exit(
            f"mounting {device} needs udisks2 to allow it for this session ({why}): "
            "mount it yourself and run ledmatrix-flash --to <mount directory>"
        )
    return mounted


def write_uf2(uf2: Path, drive: Path) -> None:
    """The module reboots once the last block lands, so the flush after it may fail."""
    try:
        fd = os.open(drive / uf2.name, os.O_WRONLY | os.O_CREAT | os.O_TRUNC)
    except OSError as e:
        sys.exit(f"cannot write {drive / uf2.name} ({e.strerror}): mount the drive writable by yourself")
    try:
        ledmatrix.write_all(fd, uf2.read_bytes())
        with contextlib.suppress(OSError):
            os.fsync(fd)
    finally:
        with contextlib.suppress(OSError):
            os.close(fd)


def main() -> None:
    parser = argparse.ArgumentParser(description="Flash the pinned LED Matrix firmware.")
    parser.add_argument("--to", type=Path, metavar="DIR", help="the mounted RPI-RP2 drive (default: find or mount it)")
    args = parser.parse_args()

    drive = args.to
    if drive is None:
        if not BOOT_DRIVE.exists():
            ports = ledmatrix.ports(ledmatrix.SERIAL)
            if not ports:
                sys.exit(f"no LED Matrix serial port (USB 32ac:0020) and no RPI-RP2 drive. {HARDWARE_SWITCH}")
            reboot_to_bootloader(ports[0])
            print(f"rebooted {ports[0]} into the bootloader")
            if not wait_for(BOOT_DRIVE.exists, 20):
                sys.exit(f"{BOOT_DRIVE} did not appear within 20 s")
        else:
            print(f"{BOOT_DRIVE} is already there; writing to whichever RP2040 it is")
        drive = mount(BOOT_DRIVE)
    before = set(ledmatrix.ports(ledmatrix.MIDI))
    write_uf2(UF2, drive)
    print(f"wrote {UF2.name} to {drive}; the module reboots into the new firmware")

    if wait_for(lambda: bool(set(ledmatrix.ports(ledmatrix.MIDI)) - before), 15):
        print("the module is back with this firmware's MIDI port; ledmatrixd picks it up by itself")
    else:
        print("the module did not come back within 15 s; if its DIP switch 2 is ON, set it OFF and reinsert it")


if __name__ == "__main__":
    main()
