#!/usr/bin/env python3
import ctypes
import os
import queue
import signal
import subprocess
import sys
import threading

import numpy as np
from sherpa_onnx.offline_recognizer import OfflineRecognizer

MODEL = "@model@"
SAMPLE_RATE = 16000
MIN_SECONDS = 0.3
PR_SET_DUMPABLE = 4


def load() -> OfflineRecognizer:
    recognizer: OfflineRecognizer = OfflineRecognizer.from_transducer(
        encoder=f"{MODEL}/encoder.int8.onnx",
        decoder=f"{MODEL}/decoder.int8.onnx",
        joiner=f"{MODEL}/joiner.int8.onnx",
        tokens=f"{MODEL}/tokens.txt",
        model_type="nemo_transducer",
        num_threads=min(8, os.cpu_count() or 1),
    )
    return recognizer


def transcribe(recognizer: OfflineRecognizer, audio: bytes) -> str:
    samples = np.frombuffer(audio[: len(audio) // 2 * 2], np.int16).astype(np.float32) / 32768
    # The model hears "Yeah." in the click of a tapped key.
    if len(samples) < MIN_SECONDS * SAMPLE_RATE:
        return ""
    stream = recognizer.create_stream()
    stream.accept_waveform(SAMPLE_RATE, samples)
    recognizer.decode_stream(stream)
    text: str = stream.result.text
    return " ".join(text.split())


class Recording:
    def __init__(self) -> None:
        self.process = subprocess.Popen(
            ["pw-record", "--raw", "--rate", str(SAMPLE_RATE), "--channels", "1", "--format", "s16", "-"],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
        )
        self.audio = b""
        self.reader = threading.Thread(target=self.drain)
        self.reader.start()

    def drain(self) -> None:
        assert self.process.stdout is not None
        self.audio = self.process.stdout.read()

    def stop(self) -> bytes:
        self.process.send_signal(signal.SIGINT)
        try:
            self.process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
        self.reader.join()
        return self.audio


def exit_on_thread_error(args: threading.ExceptHookArgs) -> None:
    threading.__excepthook__(args)
    # A daemon that can no longer transcribe must exit so the shell starts a new one.
    os._exit(1)


def main() -> None:
    libc = ctypes.CDLL(None, use_errno=True)
    # Keeps same-user processes from writing key events or transcripts into this end of the pipes through /proc/<pid>/fd.
    if libc.prctl(PR_SET_DUMPABLE, 0) != 0:
        raise OSError(ctypes.get_errno(), "prctl(PR_SET_DUMPABLE)")
    transcripts = os.fdopen(os.dup(sys.stdout.fileno()), "w", encoding="utf-8")
    # The shell commits every line of stdout to the focused window, so nothing else may write there.
    os.dup2(sys.stderr.fileno(), sys.stdout.fileno())
    recognizer = load()
    utterances: queue.Queue[tuple[str, bytes]] = queue.Queue()

    def transcribe_in_order() -> None:
        while True:
            utterance, audio = utterances.get()
            print(utterance, transcribe(recognizer, audio), file=transcripts, flush=True)

    threading.excepthook = exit_on_thread_error
    threading.Thread(target=transcribe_in_order, daemon=True).start()
    recording: Recording | None = None
    for line in sys.stdin:
        event, utterance = line.split()
        if event == "press":
            recording = Recording()
        elif event == "release" and recording is not None:
            utterances.put((utterance, recording.stop()))
            recording = None
    if recording is not None:
        recording.stop()


if __name__ == "__main__":
    main()
