"""Local-only Qwen3-ASR GPU recognition with the service's shared CPU VAD."""

import numpy as np

from voice_asr import RATE, SenseVoiceEngine, Settings


class Qwen3Engine(SenseVoiceEngine):
    """One CUDA recognizer, serialized by the service's existing admission lock."""

    id = "qwen3-asr-1.7b"
    device = "cuda:0"
    provider = "cuda"

    def __init__(self, settings: Settings):
        model_dir = settings.qwen_model_dir.resolve()
        if not model_dir.is_dir():
            raise RuntimeError(f"Qwen3-ASR model directory is missing: {model_dir}")
        try:
            import torch
        except ImportError as exc:
            raise RuntimeError("Qwen3-ASR requires CUDA-enabled PyTorch and qwen-asr") from exc

        try:
            if not torch.cuda.is_available():
                raise RuntimeError("Qwen3-ASR requires CUDA; CPU fallback is disabled")
            with torch.cuda.device(self.device):
                capability = torch.cuda.get_device_capability(self.device)
                if capability[0] < 8:
                    raise RuntimeError(
                        "Qwen3-ASR requires BF16-capable compute capability >= 8.0; "
                        f"got {capability[0]}.{capability[1]}"
                    )
                if not torch.cuda.is_bf16_supported(including_emulation=False):
                    raise RuntimeError("Qwen3-ASR requires native CUDA BF16 support")
        except RuntimeError:
            raise
        except Exception as exc:
            raise RuntimeError("Qwen3-ASR CUDA/BF16 capability check failed") from exc

        try:
            from qwen_asr import Qwen3ASRModel
        except ImportError as exc:
            raise RuntimeError("Qwen3-ASR requires the qwen-asr inference package") from exc

        # Do not construct the CPU SenseVoice recognizer. Reuse only its VAD/session plumbing.
        self.init_vad(settings)
        self.torch = torch
        try:
            self.model = Qwen3ASRModel.from_pretrained(
                str(model_dir),
                dtype=torch.bfloat16,
                device_map=self.device,
                max_inference_batch_size=1,
                max_new_tokens=512,
                local_files_only=True,
                trust_remote_code=False,
            )
        except Exception as exc:
            raise RuntimeError(
                "Qwen3-ASR local model loading on cuda:0/BF16 failed; "
                "check model assets and the CUDA-enabled PyTorch build (no CPU fallback)"
            ) from exc

    def recognize(self, samples: np.ndarray, context: str = "") -> str:
        # Never pass caller-supplied strings through the wrapper's path/URL audio interface.
        if not isinstance(samples, np.ndarray) or samples.ndim != 1:
            raise ValueError("Qwen3-ASR audio must be a mono NumPy array")
        if samples.dtype.kind not in "fi":
            raise ValueError("Qwen3-ASR audio must contain real numeric samples")
        samples = np.ascontiguousarray(samples, dtype=np.float32)
        if not np.isfinite(samples).all():
            raise ValueError("Qwen3-ASR audio contains non-finite samples")
        if samples.size == 0:
            return ""
        with self.torch.inference_mode():
            results = self.model.transcribe(audio=(samples, RATE), context=context, language=None)
        if not isinstance(results, list) or len(results) != 1:
            raise RuntimeError("Qwen3-ASR returned an invalid transcription result")
        text = getattr(results[0], "text", None)
        if not isinstance(text, str):
            # This is an upstream inference failure, not a caller argument type error.
            raise RuntimeError("Qwen3-ASR returned non-string transcription text")  # noqa: TRY004
        # Treat generated text as data: no execution, prompt feedback, or LLM post-processing.
        return text.strip()
