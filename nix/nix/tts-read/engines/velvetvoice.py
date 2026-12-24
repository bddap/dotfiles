import numpy as np
import torch
from numpy.typing import NDArray
from velvet_tts import VelvetTTS


class VelvetVoice:
    def __init__(self) -> None:
        self.tts = VelvetTTS(device="cpu", bundle="@bundle@", voice="anna", cpu_threads=torch.get_num_threads())
        self.sample_rate: int = self.tts.stream_sample_rate

    def synth(self, text: str) -> NDArray[np.float32]:
        chunks = [np.asarray(c.detach().cpu(), dtype=np.float32).reshape(-1) for c in self.tts.stream(text)]
        return np.concatenate(chunks) if chunks else np.zeros(0, np.float32)
