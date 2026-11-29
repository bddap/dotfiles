import contextlib
import io
import json
import os
import pty
import random
import re
import runpy
import select
import tempfile
import threading
import time
import tomllib
import tty
import unittest
from collections.abc import Callable, Iterator
from pathlib import Path
from typing import Any
from unittest import mock

import animate
import ledmatrix
import ledmatrix_flash
import ledmatrixd

FIRMWARE = Path(os.environ["LEDMATRIX_FIRMWARE"])
VECTORS: dict[str, Any] = json.loads((FIRMWARE / "web" / "vectors.json").read_text())
DRAW = bytes.fromhex(VECTORS["commands"]["draw"]["message"])[:1]
GET_VERSION = bytes.fromhex(VECTORS["commands"]["get_version"]["message"])[0]
PIXELS = ledmatrix.WIDTH * ledmatrix.HEIGHT
MAX_CODE = 255
BLANK = [0] * PIXELS


def from_sysex(body: bytes) -> bytes:
    out = bytearray()
    for i in range(0, len(body), 8):
        out.extend(b | (((body[i] >> j) & 1) << 7) for j, b in enumerate(body[i + 1 : i + 8]))
    return bytes(out)


def solid(value: float) -> str:
    return f"def frame(t):\n    return [[{value}] * 9 for _ in range(34)]\n"


def rows(img: list[float]) -> list[list[float]]:
    return [img[y * ledmatrix.WIDTH : (y + 1) * ledmatrix.WIDTH] for y in range(ledmatrix.HEIGHT)]


def codes_of(value: float) -> list[int]:
    return [round(value * MAX_CODE)] * PIXELS


class FakeModule:
    """A pty standing in for the module: SysEx for its MIDI port, which never answers, or
    LM frames for its serial port, which answers get-version unless `bits` is None."""

    def __init__(self, serial: bool = False, bits: int | None = 8) -> None:
        self.master, self.slave = pty.openpty()
        tty.setraw(self.slave)
        self.path = os.ttyname(self.slave)
        self.serial = serial
        self.version = None if bits is None else bytes([GET_VERSION, 0, 4, 0, 0, bits])
        self.draws: list[list[int]] = []
        self.thread = threading.Thread(target=self.serve, daemon=True)
        self.thread.start()

    def messages(self, stream: bytes) -> tuple[list[bytes], bytes]:
        found = []
        if self.serial:
            while (at := stream.find(b"LM")) >= 0 and len(stream) >= at + 4:
                end = at + 4 + int.from_bytes(stream[at + 2 : at + 4], "little")
                if end > len(stream):
                    break
                found.append(stream[at + 4 : end])
                stream = stream[end:]
        else:
            while (m := re.search(rb"\xf0\x7d([\x00-\x7f]*)\xf7", stream)) is not None:
                found.append(from_sysex(m.group(1)))
                stream = stream[m.end() :]
        return found, stream

    def serve(self) -> None:
        stream = b""
        while True:
            try:
                stream += os.read(self.master, 65536)
            except OSError:
                return
            found, stream = self.messages(stream)
            for message in found:
                if message == bytes([GET_VERSION]) and self.serial and self.version is not None:
                    os.write(self.master, animate.serial_frame(self.version))
                elif message[:1] == DRAW and len(message) == 1 + PIXELS:
                    self.draws.append(list(message[1:]))

    def close(self) -> None:
        os.close(self.slave)
        os.close(self.master)
        self.thread.join(2)


def until(condition: Callable[[], bool], seconds: float = 5.0) -> bool:
    deadline = time.monotonic() + seconds
    while not condition():
        if time.monotonic() > deadline:
            return False
        time.sleep(0.01)
    return True


Found = list[tuple[str, ledmatrix.Transport]]


def at(link: Path, transport: ledmatrix.Transport = ledmatrix.MIDI) -> Found:
    return [(str(link), transport)]


@contextlib.contextmanager
def daemon(
    source: ledmatrixd.FrameFile, discover: Callable[[], Found]
) -> Iterator[Callable[[], None]]:
    stop = threading.Event()
    thread = threading.Thread(target=ledmatrixd.run, args=(source, discover, stop.is_set))

    def finish() -> None:
        stop.set()
        thread.join(5)

    thread.start()
    try:
        yield finish
    finally:
        finish()


class Quiet(unittest.TestCase):
    def setUp(self) -> None:
        self.log = io.StringIO()
        patch = contextlib.redirect_stderr(self.log)
        patch.__enter__()
        self.addCleanup(patch.__exit__, None, None, None)
        self.dir = Path(tempfile.mkdtemp())
        self.path = self.dir / "frame.py"

    def write(self, text: str) -> None:
        tmp = self.dir / "frame.py.new"
        tmp.write_text(text)
        os.replace(tmp, self.path)

    def source(self, text: str | None = None) -> ledmatrixd.FrameFile:
        if text is not None:
            self.write(text)
        source = ledmatrixd.FrameFile(self.path)
        source.poll(0)
        return source


class Encoding(unittest.TestCase):
    def test_draw_matches_the_firmware_vectors(self) -> None:
        codes = VECTORS["draw_codes"]
        draw = VECTORS["commands"]["draw"]
        message = animate.draw_command(codes)
        self.assertEqual(message.hex(), draw["message"])
        self.assertEqual(ledmatrix.MIDI.upstream.frame(message).hex(), draw["sysex"])
        self.assertEqual(ledmatrix.SERIAL.upstream.frame(message).hex(), draw["serial"])
        self.assertEqual(list(message[1:]), codes)
        self.assertEqual(from_sysex(bytes.fromhex(draw["sysex"])[2:-1]), message)

    def test_images_must_be_34_rows_of_9(self) -> None:
        self.assertEqual(ledmatrix.to_codes([[2.0] * 9] * 34), [MAX_CODE] * PIXELS)
        self.assertEqual(ledmatrix.to_codes([[-1] * 9] * 34), BLANK)
        for bad in ([[0.0] * 9] * 33, [[0.0] * 34] * 9, [[0.0] * 306]):
            with self.assertRaises(ValueError):
                ledmatrix.to_codes(bad)


class Discovery(unittest.TestCase):
    def test_the_oldest_firmware_drawn_on_is_the_pinned_one(self) -> None:
        version = tomllib.loads((FIRMWARE / "Cargo.toml").read_text())["workspace"]["package"]["version"]
        self.assertEqual(ledmatrix.FIRMWARE, tuple(int(p) for p in version.split(".")))

    def test_finds_midi_before_serial_and_skips_other_devices(self) -> None:
        sysfs = Path(tempfile.mkdtemp())
        for usb, ids in (("1-1", ("32ac", "0020")), ("1-2", ("046d", "c52b"))):
            device = sysfs / "devices" / usb
            device.mkdir(parents=True)
            (device / "idVendor").write_text(ids[0] + "\n")
            (device / "idProduct").write_text(ids[1] + "\n")
        for node, usb, below in (
            ("tty/ttyACM0", "1-1", "1.0/tty"),
            ("sound/midiC2D0", "1-1", "1.2/sound/card2"),
            ("sound/midiC0D0", "1-2", "1.0/sound/card0"),
        ):
            parent = sysfs / "devices" / usb / f"{usb}:{below}"
            parent.mkdir(parents=True)
            (sysfs / "class" / node).mkdir(parents=True)
            (sysfs / "class" / node / "device").symlink_to(parent)
        self.assertEqual(
            ledmatrix.candidates(str(sysfs)),
            [("/dev/snd/midiC2D0", ledmatrix.MIDI), ("/dev/ttyACM0", ledmatrix.SERIAL)],
        )


class DefaultFrame(Quiet):
    def test_absent_file_draws_the_packaged_default_and_writes_nothing(self) -> None:
        source = self.source()
        self.assertEqual(os.listdir(self.dir), [])
        self.assertIsNotNone(source.codes(1.0))
        self.assertIn(str(ledmatrixd.DEFAULT_FRAME), self.log.getvalue())
        self.write(solid(0.5))
        source.poll(2)
        self.assertEqual(source.codes(2), codes_of(0.5))
        self.path.unlink()
        source.poll(3)
        self.assertNotEqual(source.codes(3), codes_of(0.5))
        self.assertEqual(source.stamp and source.stamp[0], str(ledmatrixd.DEFAULT_FRAME))
        self.assertEqual(os.listdir(self.dir), [])

    def test_location_follows_xdg_config_home(self) -> None:
        with mock.patch.dict(os.environ, {"XDG_CONFIG_HOME": str(self.dir)}):
            self.assertEqual(ledmatrixd.frame_path(), self.dir / "ledmatrix" / "frame.py")

    def test_rotates_through_every_firmware_animation_and_each_decodes_on_the_module(self) -> None:
        loaded = 5000.0
        seeded = random.Random
        source = ledmatrixd.FrameFile(self.path)
        with mock.patch("random.Random", side_effect=lambda *seed: seeded(*(seed or (1,)))):
            source.poll(loaded)
        module = FakeModule()
        self.addCleanup(module.close)
        panel = ledmatrix.Link(module.path, ledmatrix.MIDI)
        self.addCleanup(panel.close)
        every: float = runpy.run_path(str(ledmatrixd.DEFAULT_FRAME))["SWITCH_EVERY"]

        def image(name: str, t: float) -> list[int]:
            return ledmatrix.to_codes(rows(animate.ANIMATIONS[name](t - loaded)))

        shown: list[str] = []
        sent: list[list[int]] = []
        for k in range(12):
            t = loaded + k * every
            if k:
                source.codes(t)
                fading = source.codes(t + 2.0)
                assert fading is not None
                old, new = image(shown[-1], t + 2.0), [image(n, t + 2.0) for n in animate.ANIMATIONS]
                self.assertNotIn(fading, new)
                self.assertTrue(
                    any(all(min(a, b) - 1 <= c <= max(a, b) + 1 for a, b, c in zip(old, n, fading)) for n in new)
                )
            codes = source.codes(t + every / 2)
            assert codes is not None
            matches = [n for n in animate.ANIMATIONS if codes == image(n, t + every / 2)]
            self.assertEqual(len(matches), 1, f"at {t + every / 2}")
            shown.append(matches[0])
            panel.draw(codes)
            sent.append(codes)
        self.assertEqual(set(shown), {"tree", "potion", "silhouette"})
        self.assertEqual(set(shown), set(animate.ANIMATIONS))
        self.assertTrue(all(a != b for a, b in zip(shown, shown[1:])))
        self.assertTrue(until(lambda: len(module.draws) == len(sent)))
        self.assertEqual(module.draws, sent)


class HotSwap(Quiet):
    def test_loads_and_calls_frame_with_time(self) -> None:
        source = self.source("def frame(t):\n    return [[t / 10] * 9 for _ in range(34)]\n")
        self.assertEqual(source.codes(5.0), codes_of(0.5))
        self.assertEqual(source.codes(10.0), codes_of(1.0))

    def test_an_edit_takes_effect_without_a_restart(self) -> None:
        source = self.source(solid(0.2))
        self.assertEqual(source.codes(0), codes_of(0.2))
        self.write(solid(0.8))
        source.poll(0)
        self.assertEqual(source.codes(0), codes_of(0.8))
        self.path.write_text(solid(0.6))
        os.utime(self.path, ns=(1, 1))
        source.poll(0)
        self.assertEqual(source.codes(0), codes_of(0.6))

    def test_the_file_sets_the_frame_rate(self) -> None:
        source = self.source(solid(0.1))
        self.assertEqual(source.fps, ledmatrixd.FPS)
        self.write("FPS = 2\n" + solid(0.1))
        source.poll(0)
        self.assertEqual(source.fps, 2.0)
        for bad in ("0", "float('nan')", "float('inf')"):
            self.write(f"FPS = {bad}\n" + solid(0.1))
            source.poll(0)
            self.assertEqual(source.fps, 2.0)
        self.assertIn("FPS must be a number above 0", self.log.getvalue())

    def test_a_bad_file_keeps_the_last_good_function(self) -> None:
        source = self.source(solid(0.4))
        self.assertEqual(source.codes(0), codes_of(0.4))
        for bad in (
            "def frame(t):\n    return [[\n",
            "raise RuntimeError('boom at load')\n",
            "import sys\nsys.exit(3)\n",
            "frame = 3\n",
            "def frame(t):\n    raise RuntimeError('boom in frame')\n",
            "def frame(t):\n    return [[0.9] * 8]\n",
        ):
            with self.subTest(bad):
                self.write(bad)
                source.poll(1)
                self.assertEqual(source.codes(1), codes_of(0.4))
                self.assertEqual(source.codes(2), codes_of(0.4))
        log = self.log.getvalue()
        for reported in ("SyntaxError", "boom at load", "SystemExit: 3", "defines no function", "boom in frame", "expected 34 rows"):
            self.assertIn(reported, log)

    def test_a_function_failing_later_keeps_its_last_image_and_logs_once(self) -> None:
        source = self.source(
            "def frame(t):\n"
            "    if t > 0 and int(t) % 2:\n"
            "        raise RuntimeError(f'boom at {t}')\n"
            "    return [[0.5] * 9 for _ in range(34)]\n"
        )
        for t in range(1, 9):
            self.assertEqual(source.codes(t), None if t % 2 else codes_of(0.5))
        self.assertEqual(self.log.getvalue().count("RuntimeError: boom"), 1)
        self.write("def frame(t):\n    raise RuntimeError(f'boom at {t}')\n")
        source.poll(9)
        self.assertEqual(self.log.getvalue().count("RuntimeError: boom"), 2)

    def test_a_resave_failing_the_same_way_is_logged_again(self) -> None:
        source = self.source("def frame(t):\n    raise RuntimeError('boom')\n")
        self.write("def frame(t):\n    raise RuntimeError('boom')\n\n")
        source.poll(1)
        self.assertEqual(self.log.getvalue().count("RuntimeError: boom"), 2)

    def test_an_unreadable_config_location_draws_the_default(self) -> None:
        (self.dir / "ledmatrix").write_text("not a directory")
        source = ledmatrixd.FrameFile(self.dir / "ledmatrix" / "frame.py")
        source.poll(0)
        self.assertIsNotNone(source.codes(0))

    def test_nothing_drawn_until_a_function_works(self) -> None:
        source = self.source("def frame(t):\n    raise RuntimeError\n")
        self.assertIsNone(source.codes(0))
        self.write(solid(1.0))
        source.poll(0)
        self.assertEqual(source.codes(0), codes_of(1.0))


class Daemon(Quiet):
    def write(self, text: str) -> None:
        super().write("FPS = 200\n" + text)

    def setUp(self) -> None:
        super().setUp()
        self.link = self.dir / "tty"
        self.module = FakeModule()
        self.addCleanup(self.module.close)
        self.link.symlink_to(self.module.path)

    def run_daemon(self) -> contextlib.AbstractContextManager[Callable[[], None]]:
        return daemon(ledmatrixd.FrameFile(self.path), lambda: at(self.link))

    def test_frames_decode_to_the_function_image_and_repeats_are_not_sent(self) -> None:
        self.write(
            "def frame(t):\n"
            "    step = min(int(t * 20), 31)\n"
            "    return [[((x + y + step) % 256) / 255 for x in range(9)] for y in range(34)]\n"
        )
        with self.run_daemon() as stop:
            self.assertTrue(until(lambda: self.module.draws[-1:] != [] and self.module.draws[-1][0] == 31))
            stop()
        self.assertTrue(until(lambda: self.module.draws[-1] == BLANK))
        frames = self.module.draws[:-1]
        for codes in frames:
            step = codes[0]
            self.assertEqual(codes, [(x + y + step) % 256 for y in range(34) for x in range(9)])
        self.assertGreater(len(frames), 10)
        self.assertEqual(len({tuple(c) for c in frames}), len(frames))

    def test_a_hot_swap_reaches_the_panel(self) -> None:
        self.write(solid(0.2))
        with self.run_daemon():
            self.assertTrue(until(lambda: self.module.draws[-1:] == [codes_of(0.2)]))
            self.write("def frame(t):\n    return None\n")
            time.sleep(0.1)
            self.write(solid(0.7))
            self.assertTrue(until(lambda: self.module.draws[-1:] == [codes_of(0.7)]))
        self.assertTrue(until(lambda: self.module.draws[-1] == BLANK))
        self.assertEqual(self.module.draws, [codes_of(0.2), codes_of(0.7), BLANK])

    def test_recovers_when_the_module_is_replugged(self) -> None:
        self.write(solid(0.5))
        with self.run_daemon():
            self.assertTrue(until(lambda: self.module.draws == [codes_of(0.5)]))
            self.link.unlink()
            time.sleep(0.1)
            replugged = FakeModule()
            self.addCleanup(replugged.close)
            self.link.symlink_to(replugged.path)
            self.assertTrue(until(lambda: replugged.draws == [codes_of(0.5)]))
        self.assertIn("lost the LED Matrix", self.log.getvalue())

    def test_a_failed_write_reconnects(self) -> None:
        real = ledmatrix.Link.draw
        failed: list[int] = []

        def draw(link: ledmatrix.Link, codes: list[int]) -> None:
            if not failed:
                failed.append(1)
                raise OSError(5, "Input/output error")
            real(link, codes)

        self.write(solid(0.5))
        with mock.patch.object(ledmatrix.Link, "draw", draw), self.run_daemon():
            self.assertTrue(until(lambda: self.module.draws[-1:] == [codes_of(0.5)]))
        self.assertEqual(failed, [1])
        self.assertIn("Input/output error", self.log.getvalue())

    def test_falls_back_to_a_serial_port_that_answers_as_this_firmware(self) -> None:
        stock = FakeModule(serial=True, bits=None)
        good = FakeModule(serial=True)
        self.addCleanup(stock.close)
        self.addCleanup(good.close)
        self.link.unlink()
        self.write(solid(0.5))
        found = [("/nonexistent/midi", ledmatrix.MIDI), (stock.path, ledmatrix.SERIAL), (good.path, ledmatrix.SERIAL)]
        with daemon(ledmatrixd.FrameFile(self.path), lambda: found):
            self.assertTrue(until(lambda: good.draws == [codes_of(0.5)]))
        self.assertEqual(stock.draws, [])
        self.assertTrue(until(lambda: good.draws == [codes_of(0.5), BLANK]))
        log = self.log.getvalue()
        self.assertIn(f"drawing on {good.path} over serial", log)
        self.assertNotIn("waiting", log)

    def test_older_firmware_is_reported_once_with_the_fix_and_not_drawn_on(self) -> None:
        for transport in (ledmatrix.MIDI, ledmatrix.SERIAL):
            with self.subTest(transport.name):
                self.log.seek(0)
                self.log.truncate()
                older = FakeModule(serial=transport is ledmatrix.SERIAL)
                self.addCleanup(older.close)
                self.write(solid(0.5))
                calls: list[int] = []

                def discover() -> Found:
                    calls.append(1)
                    return [(older.path, transport)]

                with mock.patch.object(ledmatrix, "firmware_of", return_value=(0, 3, 0)), mock.patch.object(
                    ledmatrixd, "RECONNECT_EVERY", 0.01
                ), daemon(ledmatrixd.FrameFile(self.path), discover):
                    self.assertTrue(until(lambda: len(calls) > 5))
                self.assertEqual(older.draws, [])
                log = self.log.getvalue()
                self.assertEqual(log.count("run ledmatrix-flash"), 1, log)
                self.assertIn(f"{older.path}: firmware 0.3.0 is older than the ", log)

    def test_reads_the_firmware_version_from_the_usb_device_of_the_node(self) -> None:
        module = FakeModule()
        self.addCleanup(module.close)
        rdev = os.stat(module.path).st_rdev
        sysfs = Path(tempfile.mkdtemp())
        usb = sysfs / "devices" / "usb1" / "1-1"
        node = usb / "1-1:1.2" / "sound" / "card2" / "midiC2D0"
        node.mkdir(parents=True)
        (sysfs / "dev" / "char").mkdir(parents=True)
        (sysfs / "dev" / "char" / f"{os.major(rdev)}:{os.minor(rdev)}").symlink_to(node)
        (usb.parent / "idVendor").write_text("1d6b\n")
        (usb.parent / "bcdDevice").write_text("0618\n")
        (usb / "idVendor").write_text("32ac\n")
        self.assertIsNone(ledmatrix.firmware_of(module.path, str(sysfs)))
        (usb / "bcdDevice").write_text("0123\n")
        self.assertEqual(ledmatrix.firmware_of(module.path, str(sysfs)), (1, 2, 3))
        self.assertEqual(ledmatrix.firmware_of(module.path, "/nonexistent"), None)

    def test_a_busy_or_missing_port_is_reported(self) -> None:
        self.write(solid(0.5))
        with daemon(ledmatrixd.FrameFile(self.path), lambda: [("/nonexistent/midi", ledmatrix.MIDI)]):
            self.assertTrue(until(lambda: "/nonexistent/midi: No such file" in self.log.getvalue()))

    def test_a_low_frame_rate_still_stops_and_reloads_promptly(self) -> None:
        super().write("FPS = 0.01\n" + solid(0.2))
        with self.run_daemon() as stop:
            self.assertTrue(until(lambda: self.module.draws == [codes_of(0.2)]))
            super().write("FPS = 0.01\n" + solid(0.7))
            self.assertTrue(until(lambda: self.module.draws == [codes_of(0.2), codes_of(0.7)], 1.0))
            began = time.monotonic()
            stop()
            self.assertLess(time.monotonic() - began, 1.0)
        self.assertTrue(until(lambda: self.module.draws[-1:] == [BLANK]))

    def test_retries_are_spaced_and_an_unchanged_wait_is_logged_once(self) -> None:
        self.write(solid(0.5))
        calls: list[int] = []

        def nothing() -> Found:
            calls.append(1)
            return []

        with daemon(ledmatrixd.FrameFile(self.path), nothing):
            time.sleep(0.3)
        self.assertEqual(len(calls), 1)
        calls.clear()
        with mock.patch.object(ledmatrixd, "RECONNECT_EVERY", 0.02), daemon(ledmatrixd.FrameFile(self.path), nothing):
            time.sleep(0.3)
        self.assertGreater(len(calls), 3)
        self.assertEqual(self.log.getvalue().count("waiting for the LED Matrix"), 2)


class Flash(unittest.TestCase):
    def test_sends_the_bootloader_packet_and_copies_the_image(self) -> None:
        master, slave = pty.openpty()
        ledmatrix_flash.reboot_to_bootloader(os.ttyname(slave))
        self.assertTrue(select.select([master], [], [], 1)[0])
        self.assertEqual(os.read(master, 64), ledmatrix.STOCK_BOOTLOADER_RESET)
        os.close(slave)
        os.close(master)
        drive = Path(tempfile.mkdtemp())
        uf2 = Path(tempfile.mkdtemp()) / "ledmatrix.uf2"
        uf2.write_bytes(b"UF2\n" * 1000)
        ledmatrix_flash.write_uf2(uf2, drive)
        self.assertEqual((drive / "ledmatrix.uf2").read_bytes(), uf2.read_bytes())

    def test_the_bootloader_packet_is_the_stock_one_the_firmware_accepts(self) -> None:
        self.assertIn("32 AC 02 00", (FIRMWARE / "README.md").read_text().upper())

    def test_mount_points_with_escaped_characters(self) -> None:
        mounts = "/dev/sda1 /run/media/me/RPI\\040RP2\\134x vfat rw 0 0\n"
        with mock.patch.object(Path, "read_text", return_value=mounts):
            self.assertEqual(ledmatrix_flash.mountpoint(Path("/dev/sda1")), Path("/run/media/me/RPI RP2\\x"))


if __name__ == "__main__":
    unittest.main()
