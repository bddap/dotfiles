import threading
import time
import unittest
from typing import ClassVar, override

import numpy as np

import tts_read
from engine import Engine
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
    engine: ClassVar[Engine]

    @classmethod
    def setUpClass(cls) -> None:
        cls.engine = Engine()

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
        player = Held(self.engine, "One. Two.", 1.0, lambda error: None)
        in_flight.wait()
        player.close()
        self.assertTrue(pumped.is_set())

    def test_sentence_becomes_mono_audio_at_the_player_rate(self) -> None:
        audio = self.engine.synth("The quick brown fox jumps over the lazy dog.")
        self.assertEqual((self.engine.sample_rate, audio.ndim, audio.dtype), (tts_read.SAMPLE_RATE, 1, np.float32))
        self.assertGreater(len(audio) / tts_read.SAMPLE_RATE, 1.0)
        self.assertLess(len(audio) / tts_read.SAMPLE_RATE, 6.0)
        self.assertGreater(float(np.abs(audio).max()), 0.05)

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

        for text in (
            "Larger Y-axis numbers mean more efficient.\n\n\ufffc\n\nThis is a logarithmic graph.",
            "Larger Y-axis numbers mean more efficient.\n\n\ufffc",
        ):
            with self.subTest(text=text):
                ended: list[str | None] = []
                player = Watched(self.engine, text, 3.0, ended.append)
                while not ended and not player.unanswered:
                    context.iteration(True)
                player.close()
                self.assertFalse(player.unanswered)
                self.assertEqual(ended, [None])
                self.assertEqual(sorted(player.starts), list(range(len(player.spans))))


if __name__ == "__main__":
    unittest.main()
