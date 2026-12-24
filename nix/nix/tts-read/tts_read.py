#!/usr/bin/env python3
import gc
import os
import re
import sys
import threading
import traceback
import weakref
from collections.abc import Callable, Iterator, Sequence
from pathlib import Path
from typing import Protocol

import numpy as np
from numpy.typing import NDArray
import gi

gi.require_version("Gdk", "4.0")
gi.require_version("Gtk", "4.0")
gi.require_version("Gst", "1.0")
from gi.repository import Gdk, Gio, GLib, GObject, Gst, Gtk

SAMPLE_RATE = 24000
DEFAULT_SPEED = 2.0
THREADS = max(1, min(8, (os.cpu_count() or 2) // 2))
APP_ID = "app.tts_read"
PARAGRAPH_PAUSE = SAMPLE_RATE * 35 // 100
SILENCE = bytes(SAMPLE_RATE // 20 * 4)
BLANK_LINE = re.compile(r"\s*?\n\s*?\n")
WINDOW = SAMPLE_RATE * 30 // 1000
SEARCH = SAMPLE_RATE * 10 // 1000

Span = tuple[int, int]
Audio = NDArray[np.float32]
Highlight = Span | None

EMPTY_AUDIO: Audio = np.zeros(0, np.float32)


class Engine(Protocol):
    sample_rate: int

    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tuple[Audio, bool]]:
        """The sentences' audio in parts, each with whether it ends its sentence.

        The first sentence continues before where the engine can; None starts afresh."""


def import_kokoro() -> Callable[[], Engine]:
    from engines.kokoro import Kokoro

    return Kokoro


def import_velvetvoice() -> Callable[[], Engine]:
    from engines.velvetvoice import VelvetVoice

    return VelvetVoice


ENGINES = {"Kokoro": import_kokoro, "VelvetVoice": import_velvetvoice}
DEFAULT_ENGINE = "Kokoro"
ENGINE_FILE = Path(GLib.get_user_config_dir(), "tts-read", "engine")


def load_engine(name: str) -> Engine:
    import torch

    build = ENGINES[name]()
    # After the import: pocket_tts sets one thread when imported.
    torch.set_num_threads(THREADS)
    engine = build()
    if engine.sample_rate != SAMPLE_RATE:
        raise RuntimeError(f"engine emits {engine.sample_rate} Hz, the player plays {SAMPLE_RATE} Hz")
    return engine


def saved_engine() -> str:
    try:
        name = ENGINE_FILE.read_text().strip()
    except (OSError, UnicodeDecodeError):
        return DEFAULT_ENGINE
    return name if name in ENGINES else DEFAULT_ENGINE


def save_engine(name: str) -> None:
    ENGINE_FILE.parent.mkdir(parents=True, exist_ok=True)
    ENGINE_FILE.write_text(name + "\n")


def sentence_spans(text: str) -> list[Span]:
    spans = []
    for line in re.finditer(r"[^\n]+", text):
        for m in re.finditer(r"\S.*?(?:[.!?]+[\"”’)\]]*(?=\s|$)|$)", line.group()):
            spans.append((line.start() + m.start(), line.start() + m.end()))
    return spans


class Stretcher:
    """Changes the speed of one sentence, whose audio arrives in parts, and keeps its pitch."""

    def __init__(self, speed: float) -> None:
        self.speed = speed
        self.audio = self.out = self.weight = EMPTY_AUDIO
        self.window = np.hanning(WINDOW).astype(np.float32)
        self.next_frame = self.previous = self.emitted = 0

    def push(self, part: Audio, ends: bool) -> Audio:
        if self.speed == 1.0:
            return part
        self.audio = np.concatenate([self.audio, part])
        n = int(len(self.audio) / self.speed)
        if ends and min(n, len(self.audio)) < WINDOW:
            return np.pad(self.audio, (0, max(0, n - len(self.audio))))[:n]
        last = len(self.audio) - WINDOW
        grow = (0, n - len(self.out))
        self.out, self.weight = np.pad(self.out, grow), np.pad(self.weight, grow)
        while self.next_frame < n - WINDOW and (
            ends or max(int(self.next_frame * self.speed) + SEARCH, self.previous + WINDOW // 2) <= last
        ):
            self._add(self.next_frame, min(int(self.next_frame * self.speed), last), last)
            self.next_frame += WINDOW // 2
        if ends:
            self._add(n - WINDOW, last, last)
        # A later frame can still overlap everything from the latest frame's start on.
        ready = n if ends else max(0, self.next_frame - WINDOW // 2)
        weight = np.maximum(self.weight[self.emitted : ready], 1e-3)
        out: Audio = np.divide(self.out[self.emitted : ready], weight, dtype=np.float32)
        self.emitted = ready
        return out

    def _add(self, k: int, p: int, last: int) -> None:
        if k and SEARCH <= p < last:
            target = self.audio[self.previous + WINDOW // 2 :][:WINDOW]
            region = self.audio[p - SEARCH : p + SEARCH + WINDOW]
            p = min(p + int(np.argmax(np.correlate(region, target, "valid"))) - SEARCH, last)
        self.out[k : k + WINDOW] += self.audio[p : p + WINDOW] * self.window
        self.weight[k : k + WINDOW] += self.window
        self.previous = p


class Speech:
    """One sentence's audio, playable while it is still being synthesized."""

    def __init__(self) -> None:
        self.parts: list[Audio] = []
        self.done = self.failed = False

    def samples(self) -> int:
        return sum(len(part) for part in self.parts)


def locate(
    t: int, origin: int, spans: Sequence[Span], starts: dict[int, int], ends: dict[int, int]
) -> tuple[float, Highlight]:
    for j in range(origin, len(spans)):
        start, end = starts.get(j), ends.get(j)
        if start is None or t < start:
            return j, None
        if end is None:
            return j, spans[j]
        if t < end:
            return j + (t - start) / (end - start), spans[j]
    return len(spans), None


class Player:
    def __init__(self, engine: Engine, text: str, sentence: int, speed: float, on_done: Callable[[str | None], None]) -> None:
        self.engine, self.text, self.speed, self.on_done = engine, text, speed, on_done
        self.spans = sentence_spans(text)
        self.speeches: list[Speech | None] = [None] * len(self.spans)
        self.lock = threading.Lock()
        self.synthesizing = threading.Lock()
        self.generation = 0
        self.playing = self.done = False
        self.origin = self.next_push = self.next_part = self.pushed_ns = 0
        self.stretcher = Stretcher(speed)
        self.starts: dict[int, int] = {}
        self.ends: dict[int, int] = {}
        pipeline = Gst.parse_launch(
            "appsrc name=src format=time block=true max-bytes=%d"
            " ! audio/x-raw,format=F32LE,rate=%d,channels=1,layout=interleaved"
            " ! audioconvert ! audioresample ! autoaudiosink" % (SAMPLE_RATE * 4 // 5, SAMPLE_RATE)
        )
        assert isinstance(pipeline, Gst.Pipeline)
        self.pipeline = pipeline
        src = pipeline.get_by_name("src")
        assert src is not None
        self.src = src
        self.src.connect("need-data", self._pump)
        self.bus = self.pipeline.get_bus()
        self.bus.add_signal_watch()
        self.handlers = [
            self.bus.connect("message::eos", self._eos),
            self.bus.connect("message::error", self._error),
        ]
        self.seek(sentence)

    def seek(self, sentence: int) -> None:
        self.pipeline.set_state(Gst.State.NULL)
        with self.lock:
            self.generation += 1
            self.speeches = [None if s and s.failed else s for s in self.speeches]
            self.origin = self.next_push = max(0, min(sentence, len(self.spans) - 1))
            self.next_part = 0
            self.starts, self.ends = {}, {}
            self.pushed_ns = 0
            self.done = False
        threading.Thread(target=self._synthesize, args=(self.origin, self.generation), daemon=True).start()
        self.play()

    def set_speed(self, speed: float) -> None:
        if speed == self.speed:
            return
        sentence = int(self.position()[0])
        with self.lock:
            self.speed = speed
            self.starts, self.ends = {}, {}
        if not self.done:
            self.seek(sentence)

    def _synthesize(self, start: int, generation: int) -> None:
        sentences = [self.text[a:b] for a, b in self.spans]
        with self.synthesizing:
            parts = None
            for j in range(start, len(sentences)):
                if generation != self.generation:
                    return
                if self.speeches[j] is not None:
                    parts = None
                    continue
                if parts is None:
                    parts = self.engine.read(sentences[j - 1] if j > start else None, sentences[j:])
                speech = Speech()
                with self.lock:
                    self.speeches[j] = speech
                try:
                    while not speech.done:
                        part, ends = next(parts)
                        with self.lock:
                            speech.parts.append(np.pad(part, (0, self._pause_after(j) if ends else 0)))
                            speech.done = ends
                except Exception:
                    traceback.print_exc()
                    parts = None
                    with self.lock:
                        speech.parts.append(EMPTY_AUDIO)
                        speech.done = speech.failed = True

    def _pause_after(self, sentence: int) -> int:
        return PARAGRAPH_PAUSE if BLANK_LINE.match(self.text, self.spans[sentence][1]) else 0

    def _pump(self, src: Gst.Element, length: int) -> None:
        with self.lock:
            data = b""
            while not data:
                if self.next_push >= len(self.spans):
                    self.src.emit("end-of-stream")
                    return
                speech = self.speeches[self.next_push]
                # Playback starts on a whole sentence: that is the head start the next one is synthesized in.
                if (
                    speech is None
                    or self.next_part == len(speech.parts)
                    or (self.next_push == self.origin and not speech.done)
                ):
                    data = SILENCE
                    break
                if self.next_part == 0:
                    self.starts[self.next_push] = self.pushed_ns
                    self.stretcher = Stretcher(self.speed)
                part = speech.parts[self.next_part]
                self.next_part += 1
                ends = speech.done and self.next_part == len(speech.parts)
                data = self.stretcher.push(part, ends).tobytes()
                if ends:
                    self.ends[self.next_push] = self.pushed_ns + len(data) // 4 * Gst.SECOND // SAMPLE_RATE
                    self.next_push += 1
                    self.next_part = 0
            buf = Gst.Buffer.new_wrapped(data)
            buf.pts = self.pushed_ns
            buf.duration = len(data) // 4 * Gst.SECOND // SAMPLE_RATE
            self.pushed_ns += buf.duration
        self.src.emit("push-buffer", buf)

    def _eos(self, bus: Gst.Bus, msg: Gst.Message) -> None:
        self._done(None)

    def _error(self, bus: Gst.Bus, msg: Gst.Message) -> None:
        self._done(msg.parse_error()[0].message)

    def _done(self, error: str | None) -> None:
        self.playing = False
        self.done = True
        self.on_done(error)

    def play(self) -> None:
        self.playing = True
        self.pipeline.set_state(Gst.State.PLAYING)

    def pause(self) -> None:
        self.playing = False
        self.pipeline.set_state(Gst.State.PAUSED)

    def close(self) -> None:
        with self.lock:
            self.generation += 1
        self.pipeline.set_state(Gst.State.NULL)
        self.bus.remove_signal_watch()
        for handler in self.handlers:
            self.bus.disconnect(handler)
        self.src.disconnect_by_func(self._pump)

    def position(self) -> tuple[float, Highlight]:
        ok, t = self.pipeline.query_position(Gst.Format.TIME)
        with self.lock:
            return locate(t if ok else 0, self.origin, self.spans, self.starts, self.ends)


class Window(Gtk.ApplicationWindow):
    def __init__(self, app: "App") -> None:
        super().__init__(application=app, title="Read Aloud", default_width=640, default_height=360)
        self.app = app
        self.player: Player | None = None
        self.pending: tuple[str, int] | None = None
        self.want_read = False
        self.lit: Highlight = None
        self.speed_timer = 0
        self.set_hide_on_close(True)

        self.view = Gtk.TextView(
            editable=False,
            cursor_visible=False,
            wrap_mode=Gtk.WrapMode.WORD_CHAR,
            left_margin=12,
            right_margin=12,
            top_margin=12,
            bottom_margin=12,
        )
        self.buffer = self.view.get_buffer()
        self.tag = self.buffer.create_tag("current", background="#ffd54f", foreground="#000000")
        self.mark = self.buffer.create_mark(None, self.buffer.get_start_iter(), True)
        click = Gtk.GestureClick(button=Gdk.BUTTON_PRIMARY)
        click.connect("released", self._clicked)
        self.view.add_controller(click)
        scroller = Gtk.ScrolledWindow(child=self.view, vexpand=True)

        self.play_button = Gtk.Button(icon_name="media-playback-pause-symbolic")
        self.play_button.connect("clicked", self._play_clicked)
        self.progress = Gtk.ProgressBar(hexpand=True, valign=Gtk.Align.CENTER)
        self.speed_spin = Gtk.SpinButton.new_with_range(0.5, 3.0, 0.1)
        self.speed_spin.set_digits(1)
        self.speed_spin.set_value(DEFAULT_SPEED)
        self.speed_spin.connect("value-changed", self._speed_changed)

        names = list(ENGINES)
        self.engine_menu = Gtk.DropDown.new_from_strings(names)
        self.engine_menu.set_selected(names.index(app.engine_name))
        self.engine_menu.connect("notify::selected", self._engine_selected)

        controls = Gtk.Box(spacing=6, margin_start=6, margin_end=6, margin_top=6, margin_bottom=6)
        for w in (self.play_button, self.progress, self.engine_menu, self.speed_spin):
            controls.append(w)
        box = Gtk.Box(orientation=Gtk.Orientation.VERTICAL)
        box.append(scroller)
        box.append(controls)
        self.set_child(box)

        keys = Gtk.EventControllerKey()
        keys.connect("key-pressed", self._key)
        self.add_controller(keys)
        self.connect("close-request", self._close_request)
        self.connect("notify::is-active", self._focus_changed)
        self.view.add_tick_callback(self._tick)

    def read_primary(self) -> None:
        self.set_visible(False)
        self.present()
        self.want_read = True

    def _focus_changed(self, window: Gtk.Window, pspec: GObject.ParamSpec) -> None:
        if self.want_read and self.is_active():
            self.want_read = False
            self.get_primary_clipboard().read_text_async(None, self._got_text)

    def _got_text(self, clipboard: Gdk.Clipboard, result: Gio.AsyncResult) -> None:
        try:
            text = clipboard.read_text_finish(result) or ""
        except GLib.Error:
            text = ""
        self.start(text.strip())

    def start(self, text: str, sentence: int = 0) -> None:
        self.stop()
        self.buffer.set_text(text or "(nothing selected)")
        self.progress.set_fraction(0)
        if not text:
            return
        if self.app.engine is None:
            self.pending = text, sentence
            if self.app.failure is None:
                self.set_title("Read Aloud — loading voice…")
            else:
                self.set_title("Read Aloud — voice failed to load")
                self.buffer.set_text(self.app.failure)
            return
        self.set_title("Read Aloud")
        self.player = Player(self.app.engine, text, sentence, self.speed_spin.get_value(), self._on_done)
        self.play_button.set_icon_name("media-playback-pause-symbolic")

    def engine_changed(self) -> None:
        if self.pending:
            self.start(*self.pending)

    def _engine_selected(self, menu: Gtk.DropDown, pspec: GObject.ParamSpec) -> None:
        resume = self.pending
        if self.player:
            resume = self.player.text, 0 if self.player.done else int(self.player.position()[0])
        self.stop()
        name = list(ENGINES)[menu.get_selected()]
        self.app.switch_engine(name)
        if resume:
            self.start(*resume)
        self.view.grab_focus()
        save_engine(name)

    def stop(self) -> None:
        if self.player:
            self.player.close()
            self.player = None
        self.pending = None
        self.lit = None
        self.buffer.remove_tag(self.tag, self.buffer.get_start_iter(), self.buffer.get_end_iter())

    def toggle(self) -> None:
        if not self.player:
            return
        if self.player.playing:
            self.player.pause()
        elif self.player.done:
            self.player.seek(0)
        else:
            self.player.play()
        self.play_button.set_icon_name("media-playback-%s-symbolic" % ("pause" if self.player.playing else "start"))

    def _on_done(self, error: str | None) -> None:
        self.play_button.set_icon_name("media-playback-start-symbolic")
        if error:
            self.set_title(f"Read Aloud — {error}")

    def _play_clicked(self, button: Gtk.Button) -> None:
        self.toggle()

    def _close_request(self, window: Gtk.Window) -> bool:
        self.stop()
        return False

    def _clicked(self, gesture: Gtk.GestureClick, n_press: int, x: float, y: float) -> None:
        if not self.player or self.buffer.get_has_selection():
            return
        bx, by = self.view.window_to_buffer_coords(Gtk.TextWindowType.WIDGET, int(x), int(y))
        found, it = self.view.get_iter_at_location(bx, by)
        if found:
            offset = it.get_offset()
            self.player.seek(max((j for j, (a, _) in enumerate(self.player.spans) if a <= offset), default=0))
            self.play_button.set_icon_name("media-playback-pause-symbolic")

    def _speed_changed(self, spin: Gtk.SpinButton) -> None:
        if self.speed_timer:
            GLib.source_remove(self.speed_timer)
        self.speed_timer = GLib.timeout_add(300, self._apply_speed)

    def _apply_speed(self) -> bool:
        self.speed_timer = 0
        if self.player:
            self.player.set_speed(self.speed_spin.get_value())
            if self.player.playing:
                self.play_button.set_icon_name("media-playback-pause-symbolic")
        return GLib.SOURCE_REMOVE

    def _key(self, controller: Gtk.EventControllerKey, keyval: int, keycode: int, state: Gdk.ModifierType) -> bool:
        if keyval == Gdk.KEY_Escape:
            self.close()
        elif keyval == Gdk.KEY_space:
            self.toggle()
        else:
            return False
        return True

    def _tick(self, widget: Gtk.Widget, clock: Gdk.FrameClock) -> bool:
        if self.player:
            pos, sentence = self.player.position()
            self.progress.set_fraction(pos / len(self.player.spans))
            if sentence != self.lit:
                self.lit = sentence
                self.buffer.remove_tag(self.tag, self.buffer.get_start_iter(), self.buffer.get_end_iter())
                if sentence:
                    a, b = (self.buffer.get_iter_at_offset(i) for i in sentence)
                    self.buffer.apply_tag(self.tag, a, b)
                    self.buffer.move_mark(self.mark, a)
                    self.view.scroll_mark_onscreen(self.mark)
        return GLib.SOURCE_CONTINUE


class App(Gtk.Application):
    def __init__(self) -> None:
        super().__init__(application_id=APP_ID)
        self.engine: Engine | None = None
        self.engine_name = saved_engine()
        self.loading = False
        self.failure: str | None = None
        self.window: Window | None = None

    def do_startup(self) -> None:
        Gtk.Application.do_startup(self)
        Gst.init(None)
        self.hold()
        self._start_loading()

    def switch_engine(self, name: str) -> None:
        self.engine_name = name
        old, self.engine, self.failure = self.engine, None, None
        if not self.loading:
            self._start_loading(old)

    def _start_loading(self, old: Engine | None = None) -> None:
        self.loading = True
        released = threading.Event()
        if old is None:
            released.set()
        else:
            weakref.finalize(old, released.set)
        threading.Thread(target=self._load_engine, args=(self.engine_name, released), daemon=True).start()

    def _load_engine(self, name: str, released: threading.Event) -> None:
        # A sentence still being synthesized holds the old engine, and VelvetVoice's layers are reference cycles.
        released.wait()
        gc.collect()
        try:
            engine = load_engine(name)
        except Exception:
            GLib.idle_add(self._engine_loaded, name, None, traceback.format_exc())
            return
        GLib.idle_add(self._engine_loaded, name, engine, None)

    def _engine_loaded(self, name: str, engine: Engine | None, failure: str | None) -> bool:
        self.loading = False
        if name != self.engine_name:
            self._start_loading(engine)
            return GLib.SOURCE_REMOVE
        self.engine, self.failure = engine, failure
        if self.window:
            self.window.engine_changed()
        return GLib.SOURCE_REMOVE

    def do_activate(self) -> None:
        if self.window is None:
            self.window = Window(self)
        self.window.read_primary()


if __name__ == "__main__":
    App().run(sys.argv)
