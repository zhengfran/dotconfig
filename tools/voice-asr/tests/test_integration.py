"""Real CPU/VAD smoke tests, skipped on machines without downloaded model assets."""

from pathlib import Path

import numpy as np
import pytest

from voice_asr import SenseVoiceEngine, Settings, decode_audio

ROOT = Path(__file__).resolve().parents[1]
pytestmark = pytest.mark.skipif(
    not (ROOT / "models/model.int8.onnx").is_file(),
    reason="Run ./asrctl setup to fetch model assets",
)


@pytest.fixture(scope="module")
def engine():
    return SenseVoiceEngine(Settings(api_key="integration-test-" * 3))


@pytest.mark.parametrize("language", ["zh", "en"])
def test_real_sample(engine, language):
    data = (ROOT / "models/test_wavs" / f"{language}.wav").read_bytes()
    result = engine.transcribe(data)
    assert result["text"]
    assert result["duration"] > 1
    assert result["segments"]
    assert all(0 <= s["start"] < s["end"] <= result["duration"] + 0.001 for s in result["segments"])


def test_real_silence(engine):
    session = engine.new_session()
    assert session.feed(np.zeros(16001, dtype=np.float32), final=True) == []
    assert session.total_samples == 16001
    assert len(session.pending) == 0


def test_real_irregular_pcm_chunks_and_flush(engine):
    samples = decode_audio((ROOT / "models/test_wavs/zh.wav").read_bytes(), 60)
    session = engine.new_session()
    result = []
    for i in range(0, len(samples), 777):
        result.extend(session.feed(samples[i : i + 777]))
    result.extend(session.feed(np.empty(0, dtype=np.float32), final=True))
    assert result
    assert session.total_samples == len(samples)
    assert len(session.pending) == 0
    assert result[-1]["end"] <= len(samples) / 16000 + 0.001
