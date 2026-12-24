from collections.abc import Iterator, Sequence

import numpy as np
import torch
from numpy.typing import NDArray
from velvet_tts import VelvetTTS
from velvet_tts._stream import AudioDecoder

DECODE_FRAMES = 8
CODEC_CONTEXT_FRAMES = 16
QUIET = 0.01
LEAD = 24000 * 3 // 10


class VelvetVoice:
    def __init__(self) -> None:
        # Capacity holds the voice, two pieces of text and the audio of both.
        self.tts = VelvetTTS(device="cpu", bundle="@bundle@", voice="anna", capacity=1024, cpu_threads=torch.get_num_threads())
        self.sample_rate: int = self.tts.stream_sample_rate
        self.last: tuple[str, str, torch.Tensor] | None = None

    def read(self, before: str | None, sentences: Sequence[str]) -> Iterator[NDArray[np.float32]]:
        for sentence in sentences:
            with self.tts._lock, torch.no_grad():
                said, latents = "", torch.empty(1, 0, self.tts.model.flow_lm.ldim)
                if self.last and self.last[0] == before:
                    _, said, latents = self.last
                self.last = None
                spoken: list[NDArray[np.float32]] = []
                for piece in self.tts._split(sentence):
                    try:
                        audio, latents = self._continue(said, latents, piece)
                    except (RuntimeError, ValueError):
                        if not said:
                            raise
                        audio, latents = self._continue("", latents[:, :0], piece)
                    said = piece
                    spoken.append(audio)
                self.last = sentence, said, latents
            before = sentence
            yield np.concatenate(spoken)

    def _continue(self, said: str, context: torch.Tensor, piece: str) -> tuple[NDArray[np.float32], torch.Tensor]:
        """Speak piece as the model's own continuation of what it said, whose latents are context."""
        model, runtime = self.tts.model, self.tts._runtime(1)
        lm = model.flow_lm
        torch.manual_seed(101)
        [tail], [limit] = runtime.prefill([f"{said} {piece}"])
        # One frame at a time: velvet_tts keeps an attention mask for every other length it meets.
        for frame in ((context - lm.emb_mean) / lm.emb_std).unbind(1):
            lm.transformer(lm.input_linear(torch.where(runtime.previous.isnan(), lm.bos_emb, runtime.previous)), runtime.state)
            for offset in runtime.offsets:
                offset.add_(1)
            runtime.previous.copy_(frame[:, None])
        latents, _ = runtime.generate_latents([tail], [limit - context.shape[1]])
        # The codec is stateful too, so it hears the end of the context again before the new latents.
        heard = torch.cat([context[:, -CODEC_CONTEXT_FRAMES:], latents], dim=1)
        decoder = AudioDecoder(model, heard.shape[1])
        decoded = [np.asarray(decoder.push(block)[0], np.float32) for block in torch.split(heard, DECODE_FRAMES, dim=1)]
        audio = np.concatenate(decoded)[-latents.shape[1] * int(model.sample_rate / model.mimi.frame_rate) :]
        # The model's silence before a sentence runs from 0.3 to 0.7 s.
        start = max(0, int(np.argmax(np.abs(audio) > QUIET)) - LEAD)
        return audio[start:], latents
