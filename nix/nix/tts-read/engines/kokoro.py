import traceback
from collections.abc import Iterator, Sequence
from typing import Any

import numpy as np
import torch
from kokoro.model import KModel
from kokoro.pipeline import KPipeline
from numpy.typing import NDArray

REPO = "hexgrad/Kokoro-82M"
VOICE = "@voice@"
FRAME = 600
LEAD_FRAMES = 5
OVERLAP_FRAMES = 2
PART_FRAMES = 60
MODEL_PHONEMES = 510
WINDOW_PHONEMES = 350
PUNCTUATION = ' ;:,.!?—…"“”()'

Piece = tuple[str, bool]


class Kokoro:
    sample_rate = 24000

    def __init__(self) -> None:
        self.model = KModel(repo_id=REPO, config="@config@", model="@model@").eval()
        for module in self.model.modules():
            if hasattr(module, "weight_g"):
                torch.nn.utils.remove_weight_norm(module)
        self.pipeline = KPipeline(lang_code="a", repo_id=REPO, model=self.model)
        self.vocab: Any = self.model.vocab
        self.styles = self.pipeline.load_voice(VOICE)

    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tuple[NDArray[np.float32], bool]]:
        context = self._pieces(before)[-1][0] if before else ""
        for context, window in self._windows(context, sentences):
            yield from self._speak(context, window)

    def _windows(self, context: str, sentences: Sequence[str]) -> Iterator[tuple[str, list[Piece]]]:
        """Windows double from one piece, so the first sound comes soon and planning stays ahead of playback."""
        window: list[Piece] = []
        budget, length = 0, len(context)
        for piece in (p for s in sentences for p in self._pieces(s)):
            if window and length + 1 + len(piece[0]) > min(budget, WINDOW_PHONEMES):
                yield context, window
                budget = 2 * length
                context = window[-1][0] or context
                window, length = [], len(context)
            window.append(piece)
            length += 1 + len(piece[0])
        yield context, window

    def _pieces(self, sentence: str) -> list[Piece]:
        """The sentence's phonemes, split where they overflow the model, each with whether it ends the sentence."""
        try:
            _, tokens = self.pipeline.g2p(sentence)
        except Exception:
            traceback.print_exc()
            return [("", True)]
        split = ["".join(c for c in p if c in self.vocab) for _, p, _ in self.pipeline.en_tokenize(tokens)] or [""]
        if split[-1] and split[-1][-1] not in PUNCTUATION:
            split[-1] += "."
        return [(p[:MODEL_PHONEMES], i == len(split)) for i, p in enumerate(split, 1)]

    @torch.no_grad()
    def _speak(self, context: str, pieces: Sequence[Piece]) -> Iterator[tuple[NDArray[np.float32], bool]]:
        """Plan the pieces' timing and pitch in one pass, following context, then decode them in parts."""
        if len(context) + sum(1 + len(p) for p, _ in pieces) > MODEL_PHONEMES:
            context = ""
        text = context
        ends: list[int] = []
        for piece, _ in pieces:
            text = f"{text} {piece}".strip()
            ends.append(len(text.rstrip(PUNCTUATION)))
        if not text:
            yield from ((np.zeros(0, np.float32), ends_sentence) for _, ends_sentence in pieces)
            return

        model = self.model
        ids = torch.tensor([[0, *(self.vocab[c] for c in text), 0]])
        lengths, mask = torch.tensor([ids.shape[1]]), torch.zeros_like(ids, dtype=torch.bool)
        style = self.styles[len(text) - 1]
        timbre, prosody = style[:, :128], style[:, 128:]
        hidden = model.bert_encoder(model.bert(ids, attention_mask=(~mask).int())).transpose(-1, -2)
        hidden = model.predictor.text_encoder(hidden, prosody, lengths, mask)
        durations = torch.sigmoid(model.predictor.duration_proj(model.predictor.lstm(hidden)[0])).sum(-1)[0]
        durations = durations.round().clamp(min=1).long()
        frames = torch.repeat_interleave(torch.arange(ids.shape[1]), durations)
        pitch, energy = model.predictor.F0Ntrain(hidden.transpose(-1, -2)[:, :, frames], prosody)
        sounds = model.text_encoder(ids, lengths, mask)[:, :, frames]

        # The model is silent where a sentence's last phoneme meets its punctuation, so the cuts fall there.
        starts = [0, *durations.cumsum(0).tolist()]
        cut = starts[len(context.rstrip(PUNCTUATION)) + 1] if context else max(0, starts[1] - LEAD_FRAMES)
        for end, (_, ends_sentence) in zip(ends, pieces, strict=True):
            stop = starts[end + 1]
            if cut == stop:
                yield np.zeros(0, np.float32), ends_sentence
            while cut < stop:
                last, cut = cut, stop
                # Quiet frames hide that each part is normalized on its own.
                if context and stop - last >= 2 * PART_FRAMES:
                    a, b = last + PART_FRAMES, min(last + 2 * PART_FRAMES, stop - PART_FRAMES // 2)
                    cut = a + int(energy[0, 2 * a : 2 * b : 2].argmin())
                a, b = max(0, last - OVERLAP_FRAMES), min(len(frames), cut + OVERLAP_FRAMES)
                audio = model.decoder(sounds[:, :, a:b], pitch[:, 2 * a : 2 * b], energy[:, 2 * a : 2 * b], timbre).squeeze()
                part = np.asarray(audio[(last - a) * FRAME : (cut - a) * FRAME], dtype=np.float32)
                yield part, ends_sentence and cut == stop
