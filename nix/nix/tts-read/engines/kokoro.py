import numpy as np
from kokoro.model import KModel
from kokoro.pipeline import KPipeline
from numpy.typing import NDArray

REPO = "hexgrad/Kokoro-82M"
VOICE = "@voice@"


class Engine:
    sample_rate = 24000

    def __init__(self) -> None:
        model = KModel(repo_id=REPO, config="@config@", model="@model@").eval()
        self.pipeline = KPipeline(lang_code="a", repo_id=REPO, model=model)
        self.pipeline.load_voice(VOICE)

    def synth(self, text: str) -> NDArray[np.float32]:
        chunks = [np.asarray(r.audio, dtype=np.float32) for r in self.pipeline(text, voice=VOICE)]
        return np.concatenate(chunks) if chunks else np.zeros(0, np.float32)
