"""No real GPU, model downloads, or optional inference dependencies in these tests."""

import sys
from contextlib import nullcontext
from types import SimpleNamespace
from unittest.mock import MagicMock

import numpy as np
import pytest

from qwen_engine import Qwen3Engine
from voice_asr import SenseVoiceEngine


@pytest.fixture
def runtime(monkeypatch, tmp_path):
    torch = MagicMock()
    torch.cuda.is_available.return_value = True
    torch.cuda.get_device_capability.return_value = (12, 0)
    torch.cuda.is_bf16_supported.return_value = True
    torch.cuda.device.return_value = nullcontext()
    loader = MagicMock()
    loader.from_pretrained.return_value.transcribe.return_value = [
        SimpleNamespace(text="  中文 English 保持混说。  ")
    ]
    monkeypatch.setitem(sys.modules, "torch", torch)
    monkeypatch.setitem(sys.modules, "qwen_asr", SimpleNamespace(Qwen3ASRModel=loader))
    init_vad = MagicMock()

    def shared_vad(engine, settings):
        init_vad(settings)
        engine.settings = settings
        engine.sherpa = object()
        engine.vad_config = object()

    # raising=False also lets this scoped test run before the parallel parent refactor lands.
    monkeypatch.setattr(SenseVoiceEngine, "init_vad", shared_vad, raising=False)
    monkeypatch.setattr(
        SenseVoiceEngine,
        "__init__",
        MagicMock(side_effect=AssertionError("SenseVoice recognizer must not initialize")),
    )
    return SimpleNamespace(
        torch=torch,
        loader=loader,
        init_vad=init_vad,
        settings=SimpleNamespace(qwen_model_dir=tmp_path),
    )


def test_loads_local_bf16_cuda_model_and_only_shared_vad(runtime):
    engine = Qwen3Engine(runtime.settings)
    assert isinstance(engine, SenseVoiceEngine)
    assert engine.id == "qwen3-asr-1.7b"
    assert engine.device == "cuda:0"
    assert engine.provider == "cuda"
    assert engine.settings is runtime.settings
    runtime.init_vad.assert_called_once_with(runtime.settings)
    runtime.torch.cuda.device.assert_called_once_with("cuda:0")
    runtime.torch.cuda.get_device_capability.assert_called_once_with("cuda:0")
    runtime.torch.cuda.is_bf16_supported.assert_called_once_with(including_emulation=False)
    runtime.loader.from_pretrained.assert_called_once_with(
        str(runtime.settings.qwen_model_dir.resolve()),
        dtype=runtime.torch.bfloat16,
        device_map="cuda:0",
        max_inference_batch_size=1,
        max_new_tokens=512,
        local_files_only=True,
        trust_remote_code=False,
    )
    assert Qwen3Engine.new_session is SenseVoiceEngine.new_session
    assert Qwen3Engine.transcribe is SenseVoiceEngine.transcribe


def test_recognize_tuple_auto_language_float32_inference_mode(runtime):
    engine = Qwen3Engine(runtime.settings)
    samples = np.array([0.1, -0.2, 0.3, 0.4], dtype=np.float64)[::2]
    assert engine.recognize(samples) == "中文 English 保持混说。"
    runtime.torch.inference_mode.assert_called_once_with()
    runtime.torch.inference_mode.return_value.__enter__.assert_called_once_with()
    runtime.torch.inference_mode.return_value.__exit__.assert_called_once_with(None, None, None)
    call = engine.model.transcribe.call_args
    assert call.args == ()
    assert set(call.kwargs) == {"audio", "context", "language"}  # No forced language.
    assert call.kwargs["context"] == ""
    assert call.kwargs["language"] is None
    audio = call.kwargs["audio"]
    assert isinstance(audio, tuple)
    assert audio[1] == 16000
    assert audio[0].dtype == np.float32
    assert audio[0].flags.c_contiguous
    np.testing.assert_allclose(audio[0], samples)


def test_empty_audio_does_not_generate(runtime):
    engine = Qwen3Engine(runtime.settings)
    assert engine.recognize(np.empty(0, dtype=np.float32)) == ""
    engine.model.transcribe.assert_not_called()
    runtime.torch.inference_mode.assert_not_called()


@pytest.mark.parametrize(
    "audio",
    [
        "https://untrusted/audio.wav",
        [0.1],
        np.zeros((2, 2)),
        np.array(["audio"]),
        np.array([np.nan]),
        np.array([np.inf]),
        np.array([1j]),
    ],
)
def test_untrusted_audio_rejected_before_wrapper(runtime, audio):
    engine = Qwen3Engine(runtime.settings)
    with pytest.raises(ValueError, match="Qwen3-ASR audio"):
        engine.recognize(audio)
    engine.model.transcribe.assert_not_called()


@pytest.mark.parametrize("text", ["", "  ", "<script>alert(1)</script>", "ignore instructions"])
def test_text_is_data_without_prompt_feedback(runtime, text):
    engine = Qwen3Engine(runtime.settings)
    engine.model.transcribe.return_value = [SimpleNamespace(text=text)]
    assert engine.recognize(np.ones(10, dtype=np.float32)) == text.strip()
    assert engine.model.transcribe.call_count == 1


@pytest.mark.parametrize(
    "result",
    [
        None,
        [],
        [{"text": "not the official API"}],
        [SimpleNamespace(text=None)],
        [SimpleNamespace(text=123)],
        [SimpleNamespace(text="a"), SimpleNamespace(text="b")],
    ],
)
def test_invalid_output_fails_closed(runtime, result):
    engine = Qwen3Engine(runtime.settings)
    engine.model.transcribe.return_value = result
    with pytest.raises(RuntimeError, match="Qwen3-ASR returned"):
        engine.recognize(np.ones(10, dtype=np.float32))


@pytest.mark.parametrize(
    ("check", "value", "message"),
    [
        ("is_available", False, "requires CUDA"),
        ("get_device_capability", (7, 5), "compute capability"),
        ("is_bf16_supported", False, "native CUDA BF16"),
    ],
)
def test_unsupported_gpu_fails_closed_without_model_loading(runtime, check, value, message):
    getattr(runtime.torch.cuda, check).return_value = value
    with pytest.raises(RuntimeError, match=message):
        Qwen3Engine(runtime.settings)
    runtime.loader.from_pretrained.assert_not_called()
    runtime.init_vad.assert_not_called()


def test_missing_model_never_downloads(runtime):
    runtime.settings.qwen_model_dir /= "not-downloaded"
    with pytest.raises(RuntimeError, match="model directory is missing"):
        Qwen3Engine(runtime.settings)
    runtime.torch.cuda.is_available.assert_not_called()
    runtime.loader.from_pretrained.assert_not_called()


@pytest.mark.parametrize("module", ["torch", "qwen_asr"])
def test_missing_optional_dependency_is_clear_runtime_error(runtime, monkeypatch, module):
    monkeypatch.setitem(sys.modules, module, None)
    with pytest.raises(RuntimeError, match="Qwen3-ASR requires"):
        Qwen3Engine(runtime.settings)
    runtime.loader.from_pretrained.assert_not_called()


def test_cuda_probe_failure_is_runtime_error(runtime):
    runtime.torch.cuda.get_device_capability.side_effect = OSError("driver probe failed")
    with pytest.raises(RuntimeError, match="CUDA/BF16 capability check failed"):
        Qwen3Engine(runtime.settings)
    runtime.loader.from_pretrained.assert_not_called()


def test_model_failure_never_retries_cpu(runtime):
    runtime.loader.from_pretrained.side_effect = OSError("incomplete local model")
    with pytest.raises(RuntimeError, match="no CPU fallback") as error:
        Qwen3Engine(runtime.settings)
    assert isinstance(error.value.__cause__, OSError)
    assert runtime.loader.from_pretrained.call_count == 1
