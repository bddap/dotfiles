from collections.abc import Generator, Iterator, Sequence
from typing import NamedTuple

import numpy as np
import torch
from numpy.typing import NDArray
from velvet_tts import VelvetTTS
from velvet_tts._stream import AudioDecoder

DECODE_FRAMES = 8
CODEC_CONTEXT_FRAMES = 16
REPLAY_FRAMES = 8
QUIET = 0.01
LEAD = 24000 * 3 // 10
SENTENCE_END = np.zeros(0, np.float32), True


class Spoken(NamedTuple):
    sentence: str
    piece: str
    latents: torch.Tensor


class VelvetVoice:
    def __init__(self) -> None:
        # Capacity holds the voice, two pieces of text and the audio of both.
        self.tts = VelvetTTS(device="cpu", bundle="@bundle@", voice="anna", capacity=1024, cpu_threads=torch.get_num_threads())
        self.sample_rate: int = self.tts.stream_sample_rate
        self.last: Spoken | None = None

    @torch.no_grad()
    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[tuple[NDArray[np.float32], bool]]:
        for sentence in sentences:
            with self.tts._lock:
                yield from self._speak(before, sentence)
            yield SENTENCE_END
            before = sentence

    def _speak(self, before: str | None, sentence: str) -> Iterator[tuple[NDArray[np.float32], bool]]:
        said, latents = "", torch.empty(1, 0, self.tts.model.flow_lm.ldim)
        if self.last and self.last.sentence == before:
            said, latents = self.last.piece, self.last.latents
        self.last = None
        for piece in self.tts._split(sentence):
            latents = yield from self._continue(said, latents, piece)
            said = piece
        self.last = Spoken(sentence, said, latents)

    def _continue(
        self, said: str, context: torch.Tensor, piece: str
    ) -> Generator[tuple[NDArray[np.float32], bool], None, torch.Tensor]:
        """Speak piece as the model's own continuation of what it said, whose latents are context; return its latents."""
        model, runtime = self.tts.model, self.tts._runtime(1)
        lm = model.flow_lm
        torch.manual_seed(101)
        try:
            [tail], [limit] = runtime.prefill([f"{said} {piece}"])
        except ValueError:
            context = context[:, :0]
            [tail], [limit] = runtime.prefill([piece])
        if context.shape[1]:
            frames = torch.cat([runtime.previous, (context - lm.emb_mean) / lm.emb_std], dim=1)
            # Short blocks: velvet_tts keeps an attention mask for every length and position it meets.
            for start in range(0, context.shape[1], REPLAY_FRAMES):
                block = frames[:, :-1][:, start : start + REPLAY_FRAMES]
                lm.transformer(lm.input_linear(torch.where(block.isnan(), lm.bos_emb, block)), runtime.state)
                for offset in runtime.offsets:
                    offset.add_(block.shape[1])
            runtime.previous.copy_(frames[:, -1:])

        # The codec is stateful too, so it hears the end of the context again before the new latents.
        decoder = AudioDecoder(model, CODEC_CONTEXT_FRAMES + limit)
        if context.shape[1]:
            decoder.push(context[:, -CODEC_CONTEXT_FRAMES:])
        latents: list[torch.Tensor] = []
        undecoded = 0
        lead: NDArray[np.float32] | None = np.zeros(0, np.float32)
        end: int | None = None
        while end is None or len(latents) < end + tail:
            if context.shape[1] + len(latents) >= limit:
                raise RuntimeError(f"no end of speech in {piece!r}")
            latent, ended = runtime.step()
            if end is None and ended.item() and len(latents) >= model._MIN_FRAMES_BEFORE_EOS:
                end = len(latents)
            latents.append(latent * lm.emb_std + lm.emb_mean)
            undecoded += 1
            finished = end is not None and len(latents) == end + tail
            if undecoded < DECODE_FRAMES and not finished:
                continue
            audio = np.asarray(decoder.push(torch.cat(latents[-undecoded:], dim=1))[0], np.float32)
            undecoded = 0
            if lead is not None:
                lead = audio = np.concatenate([lead, audio])
                loud = np.abs(audio) > QUIET
                if not loud.any() and not finished:
                    continue
                # The model's silence before a sentence runs from 0.3 to 0.7 s.
                audio, lead = audio[max(0, int(loud.argmax()) - LEAD) :], None
            yield audio, False
        return torch.cat(latents, dim=1)
