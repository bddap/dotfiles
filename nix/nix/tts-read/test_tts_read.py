import itertools
import tempfile
import threading
import time
import unittest
import weakref
from collections.abc import Iterator, Sequence
from pathlib import Path
from typing import ClassVar, override
from unittest import mock

import numpy as np
import torch

import tts_read
from engines.kokoro import MODEL_PHONEMES, Kokoro
from engines.velvetvoice import VelvetVoice
from gi.repository import GLib, Gst


class SentenceSpans(unittest.TestCase):
    def test_spans_cover_sentences_in_order(self) -> None:
        text = "First one.  Second, with a comma! Third?\nA line without a terminator\n\n  Version 2.0 shipped (quoted.) \"Yes.\""
        spans = tts_read.sentence_spans(text)
        self.assertEqual(
            [text[a:b] for a, b in spans],
            ["First one.", "Second, with a comma!", "Third?", "A line without a terminator", "Version 2.0 shipped (quoted.)", '"Yes."'],
        )


class Stretch(unittest.TestCase):
    def tone(self, seconds: float, hz: float) -> tts_read.Audio:
        t = np.arange(int(seconds * tts_read.SAMPLE_RATE) + 1) / tts_read.SAMPLE_RATE
        return np.sin(2 * np.pi * hz * t).astype(np.float32)

    def peak_hz(self, audio: tts_read.Audio) -> float:
        spectrum = np.abs(np.fft.rfft(audio))
        return float(np.argmax(spectrum) * tts_read.SAMPLE_RATE / len(audio))

    def test_speed_scales_length_and_keeps_pitch(self) -> None:
        tone = self.tone(1.0, 440.0)
        for speed in (0.5, 1.5, 2.0, 3.0):
            out = tts_read.stretch(tone, speed)
            self.assertEqual(len(out), int(len(tone) / speed))
            self.assertAlmostEqual(self.peak_hz(out), 440.0, delta=6.0)
            self.assertLess(np.abs(out).max(), 1.5)

    def test_last_samples_reach_the_output(self) -> None:
        for speed in (0.5, 2.0, 3.0):
            audio = np.zeros(int(1.01 * tts_read.SAMPLE_RATE), np.float32)
            audio[-60:] = 1.0
            out = tts_read.stretch(audio, speed)
            self.assertGreater(np.abs(out[-tts_read.WINDOW :]).max(), 0.5)
            self.assertEqual(np.abs(out[: -2 * tts_read.WINDOW]).max(), 0.0)

    def test_short_audio_keeps_the_length_contract(self) -> None:
        short = self.tone(0.02, 440.0)
        for speed in (0.5, 3.0):
            out = tts_read.stretch(short, speed)
            self.assertEqual((len(out), out.dtype), (int(len(short) / speed), np.float32))

    def test_speed_one_is_identity(self) -> None:
        tone = self.tone(0.2, 440.0)
        self.assertIs(tts_read.stretch(tone, 1.0), tone)


class Locate(unittest.TestCase):
    spans: ClassVar[list[tts_read.Span]] = [(0, 9), (10, 19)]
    chunks: ClassVar[list[tts_read.Audio | None]] = [
        np.zeros(2 * tts_read.SAMPLE_RATE, np.float32),
        np.zeros(1 * tts_read.SAMPLE_RATE, np.float32),
    ]
    starts: ClassVar[dict[int, int]] = {0: 0, 1: int(3e9)}

    def test_silence_gap_between_chunks_lights_nothing(self) -> None:
        self.assertEqual(tts_read.locate(int(2.5e9), 0, self.spans, self.starts, self.chunks, 1.0), (1, None))

    def test_sentence_is_found_relative_to_its_chunk_start(self) -> None:
        pos, sentence = tts_read.locate(int(3.2e9), 0, self.spans, self.starts, self.chunks, 1.0)
        self.assertAlmostEqual(pos, 1.2)
        self.assertEqual(sentence, (10, 19))
        self.assertEqual(tts_read.locate(int(1.5e9), 0, self.spans, self.starts, self.chunks, 1.0), (0.75, (0, 9)))

    def test_origin_skips_sentences_before_the_seek_point(self) -> None:
        self.assertEqual(tts_read.locate(int(0.25e9), 1, self.spans, {1: 0}, self.chunks, 1.0), (1.25, (10, 19)))

    def test_speed_scales_chunk_duration(self) -> None:
        self.assertEqual(tts_read.locate(int(0.5e9), 0, self.spans, self.starts, self.chunks, 2.0), (0.5, (0, 9)))
        self.assertEqual(tts_read.locate(int(1.5e9), 0, self.spans, self.starts, self.chunks, 2.0), (1, None))

    def test_empty_chunk_is_stepped_over(self) -> None:
        chunks = [tts_read.EMPTY_AUDIO, self.chunks[1]]
        self.assertEqual(tts_read.locate(int(0.2e9), 0, self.spans, {0: 0, 1: 0}, chunks, 1.0), (1.2, (10, 19)))

    def test_unpushed_chunk_waits_and_end_is_past_last_chunk(self) -> None:
        self.assertEqual(tts_read.locate(int(0.5e9), 0, self.spans, {0: 0}, self.chunks, 1.0), (0.25, (0, 9)))
        self.assertEqual(tts_read.locate(int(2.5e9), 0, self.spans, {0: 0}, self.chunks, 1.0), (1, None))
        self.assertEqual(tts_read.locate(int(9e9), 0, self.spans, self.starts, self.chunks, 1.0), (2, None))


class Synthesis(unittest.TestCase):
    engines: ClassVar[dict[str, tts_read.Engine]]

    @classmethod
    def setUpClass(cls) -> None:
        cls.engines = {name: tts_read.load_engine(name) for name in tts_read.ENGINES}

    def test_importing_an_engine_leaves_the_thread_count(self) -> None:
        self.assertEqual(torch.get_num_threads(), tts_read.THREADS)

    def test_close_mid_pump_raises_nothing(self) -> None:
        in_flight, pumped = threading.Event(), threading.Event()

        class Held(tts_read.Player):
            @override
            def _synthesize(self, start: int, generation: int) -> None:
                pass

            @override
            def _pump(self, src: Gst.Element, length: int) -> None:
                in_flight.set()
                while self.pipeline.target_state != Gst.State.NULL:
                    time.sleep(0.001)
                super()._pump(src, length)
                pumped.set()

        Gst.init(None)
        player = Held(self.engines[tts_read.DEFAULT_ENGINE], "One. Two.", 1, 1.0, lambda error: None)
        self.assertEqual(player.origin, 1)
        in_flight.wait()
        player.close()
        self.assertTrue(pumped.is_set())

    def test_sentence_becomes_mono_audio_at_the_player_rate(self) -> None:
        for name, engine in self.engines.items():
            with self.subTest(engine=name):
                [audio] = engine.read(None, ["The quick brown fox jumps over the lazy dog."])
                self.assertEqual((engine.sample_rate, audio.ndim, audio.dtype), (tts_read.SAMPLE_RATE, 1, np.float32))
                self.assertGreater(len(audio) / tts_read.SAMPLE_RATE, 1.0)
                self.assertLess(len(audio) / tts_read.SAMPLE_RATE, 6.0)
                self.assertGreater(float(np.abs(audio).max()), 0.05)

    def silence_around(self, audio: tts_read.Audio) -> tuple[float, float]:
        loud = np.flatnonzero(np.abs(audio) > 0.02)
        return loud[0] / tts_read.SAMPLE_RATE, (len(audio) - loud[-1]) / tts_read.SAMPLE_RATE

    def test_sentences_join_without_dead_air(self) -> None:
        sentences = ["Fog had rolled in overnight.", "The harbor was quiet.", "Nobody had told the lamp."]
        for name, engine in self.engines.items():
            with self.subTest(engine=name):
                flowing = list(engine.read(None, sentences))
                self.assertEqual(len(flowing), len(sentences))
                edges = [self.silence_around(audio) for audio in flowing]
                self.assertLess(max(lead for lead, _ in edges), 0.35)
                for (_, tail), (lead, _) in zip(edges, edges[1:]):
                    self.assertGreater(tail + lead, 0.1)
                    self.assertLess(tail + lead, 0.75)

    def test_a_sentence_is_spoken_differently_as_a_continuation(self) -> None:
        for name, engine in self.engines.items():
            with self.subTest(engine=name):
                before, sentence = "The harbor was quiet.", "Nobody had told the lamp."
                [alone] = engine.read(None, [sentence])
                _, following = engine.read(None, [before, sentence])
                list(engine.read(None, [before]))
                [resumed] = engine.read(before, [sentence])
                self.assertNotEqual(len(alone), len(resumed))
                self.assertEqual(len(following), len(resumed))

    def test_a_sentence_longer_than_the_model_is_one_audio(self) -> None:
        sentences = ["We saw " + ", ".join(["a boat near the rocks"] * 30) + ".", "It drifted."]
        for name, engine in self.engines.items():
            with self.subTest(engine=name):
                long, short = engine.read(None, sentences)
                self.assertGreater(len(long) / tts_read.SAMPLE_RATE, 20)
                self.assertLess(len(short) / tts_read.SAMPLE_RATE, 3)

    def test_kokoro_plans_every_window_after_its_context(self) -> None:
        engine = self.engines["Kokoro"]
        assert isinstance(engine, Kokoro)
        sentence = "The keeper raised his glass and watched it drift, " + "and he counted the waves, " * 6 + "until dark."
        windows = list(engine._windows("", [sentence] * 6))
        self.assertEqual(sum(len(window) for _, window in windows), 6)
        self.assertEqual(windows[0][0], "")
        for (_, before), (context, window) in zip(windows, windows[1:]):
            self.assertEqual(context, before[-1][0])
            self.assertLessEqual(len(context) + sum(1 + len(p) for p, _ in window), MODEL_PHONEMES)

    def test_a_sentence_kokoro_cannot_phonemize_costs_no_other(self) -> None:
        with mock.patch("traceback.print_exc") as printed:
            lengths = [len(audio) for audio in self.engines["Kokoro"].read(None, ["One.", "1" * 400, "Two."])]
        printed.assert_called_once()
        self.assertEqual([n > 0 for n in lengths], [True, False, True])

    def test_velvetvoice_starts_afresh_when_it_cannot_continue(self) -> None:
        engine = self.engines["VelvetVoice"]
        assert isinstance(engine, VelvetVoice)
        said: list[str] = []
        speak = engine._continue

        def fails_in_context(before: str, context: torch.Tensor, piece: str) -> tuple[tts_read.Audio, torch.Tensor]:
            said.append(before)
            if before:
                raise RuntimeError("expected by the test")
            return speak(before, context, piece)

        with mock.patch.object(engine, "_continue", fails_in_context):
            lengths = [len(audio) for audio in engine.read(None, ["One.", "Two."])]
        self.assertEqual(said, ["", "One.", ""])
        self.assertTrue(all(lengths))

    def test_image_placeholder_lines_play_through(self) -> None:
        Gst.init(None)
        context = GLib.MainContext.default()

        class Watched(tts_read.Player):
            answers = 0
            unanswered = False

            def _answered(self, *_: object) -> Gst.FlowReturn:
                self.answers += 1
                return Gst.FlowReturn.OK

            @override
            def _pump(self, src: Gst.Element, length: int) -> None:
                if not self.answers:
                    for signal in ("push-buffer", "end-of-stream"):
                        src.connect(signal, self._answered)
                before = self.answers
                super()._pump(src, length)
                if self.answers == before:
                    self.unanswered = True
                    context.wakeup()

        texts = (
            "Larger Y-axis numbers mean more efficient.\n\n\ufffc\n\nThis is a logarithmic graph.",
            "Larger Y-axis numbers mean more efficient.\n\n\ufffc",
        )
        for (name, engine), text in itertools.product(self.engines.items(), texts):
            with self.subTest(engine=name, text=text):
                ended: list[str | None] = []
                player = Watched(engine, text, 0, 3.0, ended.append)
                while not ended and not player.unanswered:
                    context.iteration(True)
                player.close()
                self.assertFalse(player.unanswered)
                self.assertEqual(ended, [None])
                self.assertEqual(sorted(player.starts), list(range(len(player.spans))))


class Silent:
    sample_rate = tts_read.SAMPLE_RATE

    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tts_read.Audio]:
        yield from (tts_read.EMPTY_AUDIO for _ in sentences)


class Script(Silent):
    """Yields one sample per sentence and records what it was asked to follow."""

    def __init__(self, failing: str = "") -> None:
        self.asked: list[tuple[str | None, list[str]]] = []
        self.failing = failing

    @override
    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tts_read.Audio]:
        self.asked.append((before, list(sentences)))
        for sentence in sentences:
            if sentence == self.failing:
                raise RuntimeError("expected by the test")
            yield np.ones(1, np.float32)


class ReadAhead(unittest.TestCase):
    def player(self, engine: Script, text: str, start: int = 0) -> tts_read.Player:
        Gst.init(None)
        with mock.patch.object(tts_read.Player, "play"), mock.patch.object(threading.Thread, "start"):
            player = tts_read.Player(engine, text, start, 1.0, lambda error: None)
        self.addCleanup(player.close)
        return player

    def test_a_seek_starts_fresh_and_a_cached_sentence_is_followed(self) -> None:
        engine = Script()
        player = self.player(engine, "One. Two. Three. Four.", 2)
        player._synthesize(2, player.generation)
        self.assertEqual(engine.asked, [(None, ["Three.", "Four."])])
        player.chunks[3] = None
        player._synthesize(0, player.generation)
        self.assertEqual(engine.asked[1:], [(None, ["One.", "Two.", "Three.", "Four."]), ("Three.", ["Four."])])

    def test_a_failed_sentence_is_skipped(self) -> None:
        engine = Script("Two.")
        player = self.player(engine, "One. Two. Three.")
        with mock.patch("traceback.print_exc"):
            player._synthesize(0, player.generation)
        self.assertEqual([len(c) for c in player.chunks if c is not None], [1, 0, 1])
        self.assertEqual(engine.asked[-1], ("Two.", ["Three."]))

    def test_a_seek_stops_the_read_after_the_sentence_in_flight(self) -> None:
        player: tts_read.Player

        class Interrupted(Script):
            @override
            def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tts_read.Audio]:
                for audio in super().read(before, sentences):
                    with mock.patch.object(threading.Thread, "start"), mock.patch.object(player, "play"):
                        player.seek(0)
                    yield audio

        player = self.player(Interrupted(), "One. Two. Three.")
        player._synthesize(0, player.generation)
        self.assertEqual([chunk is None for chunk in player.chunks], [False, True, True])

    def test_only_a_blank_line_lengthens_the_pause(self) -> None:
        player = self.player(Script(), "One. Two.\nThree.\n \nFour.")
        player._synthesize(0, player.generation)
        pause = tts_read.PARAGRAPH_PAUSE
        self.assertEqual([len(c) for c in player.chunks if c is not None], [1, 1, 1 + pause, 1])


class EngineChoice(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.file = Path(directory.name, "tts-read", "engine")
        self.enterContext(mock.patch.object(tts_read, "ENGINE_FILE", self.file))

    def test_choice_survives_a_restart(self) -> None:
        self.assertEqual(tts_read.App().engine_name, "Kokoro")
        tts_read.save_engine("VelvetVoice")
        self.assertEqual(tts_read.App().engine_name, "VelvetVoice")

    def test_unknown_choice_falls_back_to_the_default(self) -> None:
        self.file.parent.mkdir()
        for stored in (b"gone\n", b"", b"\xff"):
            with self.subTest(stored=stored):
                self.file.write_bytes(stored)
                self.assertEqual(tts_read.App().engine_name, "Kokoro")

    def test_switch_while_loading_loads_only_the_last_choice_next(self) -> None:
        release, returned = threading.Event(), threading.Event()
        velvetvoice = Silent()

        def slow_kokoro() -> tts_read.Engine:
            release.wait()
            time.sleep(0.05)
            returned.set()
            return Silent()

        def build_velvetvoice() -> tts_read.Engine:
            self.assertTrue(returned.is_set())
            return velvetvoice

        engines = {"Kokoro": lambda: slow_kokoro, "VelvetVoice": lambda: build_velvetvoice}
        with mock.patch.object(tts_read, "ENGINES", engines):
            app = tts_read.App()
            app._start_loading()
            app.switch_engine("VelvetVoice")
            release.set()
            self.settle(app)
        self.assertIs(app.engine, velvetvoice)

    def test_switch_mid_sentence_frees_the_old_engine_before_the_next_loads(self) -> None:
        speaking, finish = threading.Event(), threading.Event()
        model: list[weakref.ref[Model]] = []

        class Model:
            def __init__(self) -> None:
                self.layer = self

        class Speaking(Silent):
            def __init__(self) -> None:
                self.model = Model()
                model.append(weakref.ref(self.model))

            @override
            def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tts_read.Audio]:
                speaking.set()
                finish.wait()
                return super().read(before, sentences)

        def build_velvetvoice() -> tts_read.Engine:
            self.assertIsNone(model[0]())
            return Silent()

        Gst.init(None)
        engines = {"Kokoro": lambda: Speaking, "VelvetVoice": lambda: build_velvetvoice}
        with mock.patch.object(tts_read, "ENGINES", engines):
            app = tts_read.App()
            app._start_loading()
            self.settle(app)
            assert app.engine is not None
            player = tts_read.Player(app.engine, "One. Two.", 0, 1.0, lambda error: None)
            speaking.wait()
            player.close()
            del player
            app.switch_engine("VelvetVoice")
            finish.set()
            self.settle(app)
        self.assertIsNone(app.failure)

    def settle(self, app: tts_read.App) -> None:
        while app.loading:
            GLib.MainContext.default().iteration(True)


if __name__ == "__main__":
    unittest.main()
