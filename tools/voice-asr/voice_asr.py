"""Authenticated, bounded SenseVoice CPU HTTP and PCM WebSocket service."""

import asyncio
import hmac
import json
import math
import os
import shutil
import subprocess
import time
from collections import deque
from contextlib import asynccontextmanager
from dataclasses import dataclass
from pathlib import Path
from urllib.parse import urlsplit

import numpy as np
from fastapi import FastAPI, HTTPException, Request, WebSocket, WebSocketDisconnect
from fastapi.responses import FileResponse, JSONResponse, PlainTextResponse
from fastapi.staticfiles import StaticFiles
from starlette.concurrency import run_in_threadpool
from starlette.datastructures import UploadFile

ROOT = Path(__file__).resolve().parent
RATE = 16000
MODEL = "sensevoice-small"
MAX_PROMPT_CHARS = 1000
SEGMENTATION_MODEL = "diarization/segmentation-3.0.onnx"
SPEAKER_MODEL = "diarization/3dspeaker_speech_eres2net_base_sv_zh-cn_3dspeaker_16k.onnx"
MIN_TURN_SECONDS = 1.0  # shorter speaker turns stay with a neighbour and get no voiceprint


@dataclass(frozen=True)
class Settings:
    api_key: str
    model_dir: Path = ROOT / "models"
    threads: int = 4
    backend: str = "sensevoice"
    qwen_model_dir: Path = ROOT / "models" / "qwen3-asr-1.7b"
    max_upload_bytes: int = 16 * 1024 * 1024
    max_audio_seconds: int = 60
    max_ws_connections: int = 4
    transcriptions_per_minute: int = 30
    models_per_minute: int = 120

    def __post_init__(self):
        if len(self.api_key) < 32 or not self.api_key.isascii():
            raise ValueError("ASR_API_KEY must be at least 32 ASCII characters; run ./asrctl setup")
        if self.backend not in ("sensevoice", "qwen3"):
            raise ValueError("backend must be sensevoice or qwen3")
        if not 1 <= self.threads <= 32:
            raise ValueError("ASR_THREADS must be between 1 and 32")
        if not 1 <= self.transcriptions_per_minute <= 600:
            raise ValueError("ASR_TRANSCRIPTIONS_PER_MINUTE must be between 1 and 600")
        if not 1 <= self.models_per_minute <= 6000:
            raise ValueError("ASR_MODELS_PER_MINUTE must be between 1 and 6000")

    @classmethod
    def from_env(cls):
        return cls(
            api_key=os.environ.get("ASR_API_KEY", ""),
            model_dir=Path(os.environ.get("ASR_MODEL_DIR", str(ROOT / "models"))).resolve(),
            threads=int(os.environ.get("ASR_THREADS", "4")),
            transcriptions_per_minute=int(os.environ.get("ASR_TRANSCRIPTIONS_PER_MINUTE", "30")),
            models_per_minute=int(os.environ.get("ASR_MODELS_PER_MINUTE", "120")),
        )


def valid_token(token: str, expected: str) -> bool:
    return isinstance(token, str) and hmac.compare_digest(token.encode(), expected.encode())


def decode_audio(data: bytes, max_seconds: int) -> np.ndarray:
    """No filenames, URLs or shell evaluation; ffmpeg may only read its input pipe."""
    if not data:
        raise HTTPException(400, "Empty audio file")
    try:
        result = subprocess.run(
            [
                "ffmpeg",
                "-nostdin",
                "-hide_banner",
                "-loglevel",
                "error",
                "-threads",
                "1",
                "-protocol_whitelist",
                "pipe",
                "-i",
                "pipe:0",
                "-vn",
                "-sn",
                "-dn",
                "-t",
                str(max_seconds + 0.1),
                "-ac",
                "1",
                "-ar",
                str(RATE),
                "-f",
                "f32le",
                "pipe:1",
            ],
            input=data,
            capture_output=True,
            timeout=30,
            check=False,
        )
    except subprocess.TimeoutExpired as e:
        raise HTTPException(408, "Audio decoding exceeded 30 seconds") from e
    if result.returncode or not result.stdout:
        # ffmpeg diagnostics can contain user-controlled metadata; never return or log them.
        raise HTTPException(400, "Invalid or unsupported audio file")
    samples = np.frombuffer(result.stdout, dtype="<f4").copy()
    if len(samples) > max_seconds * RATE:
        raise HTTPException(413, f"Audio exceeds {max_seconds} seconds; send shorter chunks")
    if not np.isfinite(samples).all():
        raise HTTPException(400, "Invalid non-finite audio samples")
    return samples


class SenseVoiceEngine:
    """All methods execute under one CPU admission lock, off the async event loop."""

    id = MODEL
    provider = "cpu"

    def __init__(self, settings: Settings):
        self.init_vad(settings)
        for name in ("model.int8.onnx", "tokens.txt"):
            if not (settings.model_dir / name).is_file():
                raise RuntimeError(f"Missing model asset {name}; run ./asrctl setup")
        self.recognizer = self.sherpa.OfflineRecognizer.from_sense_voice(
            model=str(settings.model_dir / "model.int8.onnx"),
            tokens=str(settings.model_dir / "tokens.txt"),
            num_threads=settings.threads,
            provider="cpu",
            language="auto",
            use_itn=True,
        )

    def init_vad(self, settings: Settings):
        import sherpa_onnx

        self.settings = settings
        self.sherpa = sherpa_onnx
        if not shutil.which("ffmpeg"):
            raise RuntimeError("ffmpeg not found")
        if not (settings.model_dir / "silero_vad.onnx").is_file():
            raise RuntimeError("Missing silero_vad.onnx; run ./asrctl setup")
        self.vad_config = sherpa_onnx.VadModelConfig()
        self.vad_config.silero_vad.model = str(settings.model_dir / "silero_vad.onnx")
        self.vad_config.silero_vad.min_silence_duration = 0.5
        self.vad_config.silero_vad.min_speech_duration = 0.25
        self.vad_config.silero_vad.max_speech_duration = 15
        self.vad_config.sample_rate = RATE
        self.vad_config.num_threads = 1
        self.vad_config.provider = "cpu"
        models = [settings.model_dir / SEGMENTATION_MODEL, settings.model_dir / SPEAKER_MODEL]
        self.speakers = SpeakerAnalyzer(sherpa_onnx, *models, settings.threads) if all(
            m.is_file() for m in models) else None

    def new_session(self, context: str = "", turns: list | None = None):
        return AudioSession(self, context, turns)

    def recognize(self, samples: np.ndarray, context: str = "") -> str:
        # SenseVoice has no biasing input; context is accepted and ignored.
        stream = self.recognizer.create_stream()
        stream.accept_waveform(RATE, samples)
        self.recognizer.decode_stream(stream)
        return stream.result.text.strip()

    def transcribe(self, data: bytes, context: str = "", speakers: bool = False) -> dict:
        start = time.perf_counter()
        samples = decode_audio(data, self.settings.max_audio_seconds)
        session = self.new_session(context, self.speakers.turns(samples) if speakers else None)
        # Drain after every window so no queue grows with file duration.
        segments = session.feed(samples, final=True)
        return {
            "text": " ".join(s["text"] for s in segments),
            "model": self.id,
            "duration": round(len(samples) / RATE, 3),
            "processing_seconds": round(time.perf_counter() - start, 4),
            "segments": segments,
        }


class SpeakerAnalyzer:
    """CPU speaker diarization and voiceprints (pyannote segmentation + 3D-Speaker ERes2Net)."""

    def __init__(self, sherpa, segmentation: Path, speaker: Path, threads: int):
        embedding = sherpa.SpeakerEmbeddingExtractorConfig(model=str(speaker), num_threads=threads)
        config = sherpa.OfflineSpeakerDiarizationConfig(
            segmentation=sherpa.OfflineSpeakerSegmentationModelConfig(
                pyannote=sherpa.OfflineSpeakerSegmentationPyannoteModelConfig(model=str(segmentation)),
                num_threads=threads,
            ),
            embedding=embedding,
            clustering=sherpa.FastClusteringConfig(num_clusters=-1, threshold=0.5),
        )
        if not config.validate():
            raise RuntimeError("Invalid speaker diarization model configuration")
        self.diarizer = sherpa.OfflineSpeakerDiarization(config)
        self.extractor = sherpa.SpeakerEmbeddingExtractor(embedding)

    def turns(self, samples: np.ndarray) -> list[tuple[float, float, int]]:
        result = self.diarizer.process(np.ascontiguousarray(samples, dtype=np.float32))
        return [(t.start, t.end, t.speaker) for t in result.sort_by_start_time()]

    def embedding(self, samples: np.ndarray) -> list[float] | None:
        if len(samples) < MIN_TURN_SECONDS * RATE:
            return None
        stream = self.extractor.create_stream()
        stream.accept_waveform(RATE, samples)
        stream.input_finished()
        vector = np.array(self.extractor.compute(stream), dtype=np.float32)
        norm = float(np.linalg.norm(vector))
        return [round(float(x), 5) for x in vector / norm] if norm else None


def speaker_cuts(turns: list[tuple[float, float, int]], start: float, end: float) -> list[float]:
    """Times inside [start, end] where diarization hears a different speaker take over."""
    cuts, last = [], start
    inside = [t for t in turns if t[1] > start and t[0] < end]
    for before, after in zip(inside, inside[1:]):
        if before[2] == after[2]:
            continue
        cut = (before[1] + after[0]) / 2
        if cut - last >= MIN_TURN_SECONDS and end - cut >= MIN_TURN_SECONDS:
            cuts.append(cut)
            last = cut
    return cuts


class AudioSession:
    def __init__(self, engine: SenseVoiceEngine, context: str = "", turns: list | None = None):
        self.engine = engine
        self.context = context
        # Diarization turns of the whole input; set only when speaker voiceprints are wanted.
        self.turns = turns
        self.vad = engine.sherpa.VoiceActivityDetector(engine.vad_config, buffer_size_in_seconds=30)
        self.pending = np.empty(0, dtype=np.float32)
        self.total_samples = 0

    def _drain(self) -> list[dict]:
        segments = []
        while not self.vad.empty():
            front = self.vad.front
            samples = np.array(front.samples, dtype=np.float32, copy=True)
            start = front.start / RATE
            self.vad.pop()
            pieces = [(start, samples)]
            if self.turns is not None:
                bounds = [round((c - start) * RATE) for c in
                          speaker_cuts(self.turns, start, start + len(samples) / RATE)]
                pieces = [(start + a / RATE, samples[a:b]) for a, b in
                          zip([0, *bounds], [*bounds, len(samples)])]
            for piece_start, piece in pieces:
                text = self.engine.recognize(piece, self.context)
                if not text:
                    continue
                segment = {
                    "text": text,
                    "start": round(piece_start, 3),
                    "end": round(min(piece_start + len(piece) / RATE, self.total_samples / RATE), 3),
                }
                if self.turns is not None:
                    segment["embedding"] = self.engine.speakers.embedding(piece)
                segments.append(segment)
        return segments

    def feed(self, samples: np.ndarray, final: bool = False) -> list[dict]:
        self.total_samples += len(samples)
        data = np.concatenate((self.pending, samples))
        window = self.engine.vad_config.silero_vad.window_size
        segments = []
        end = len(data) - len(data) % window
        for offset in range(0, end, window):
            self.vad.accept_waveform(data[offset : offset + window])
            segments.extend(self._drain())
        self.pending = data[end:].copy()
        if final:
            if len(self.pending):
                padded = np.pad(self.pending, (0, window - len(self.pending)))
                self.vad.accept_waveform(padded)
                self.pending = np.empty(0, dtype=np.float32)
            self.vad.flush()
            segments.extend(self._drain())
        return segments


class Guard:
    """Authenticate before parsing multipart; cap and time-bound uploads before spooling."""

    def __init__(self, app, settings: Settings, cpu_lock: asyncio.Lock):
        self.app, self.settings, self.cpu_lock = app, settings, cpu_lock
        # One worker and one shared key: bounded global quotas, not spoofable IP headers.
        # State is process-local and resets on restart; this is not edge DDoS protection.
        self.quotas = {
            ("POST", "/v1/audio/transcriptions"): (settings.transcriptions_per_minute, deque()),
            ("GET", "/v1/models"): (settings.models_per_minute, deque()),
        }

    async def __call__(self, scope, receive, send):
        if scope["type"] != "http":
            return await self.app(scope, receive, send)

        async def safe_send(message):
            if message["type"] == "http.response.start":
                message.setdefault("headers", []).extend(
                    [
                        (b"cache-control", b"no-store"),
                        (b"x-content-type-options", b"nosniff"),
                        (b"referrer-policy", b"no-referrer"),
                        (
                            b"content-security-policy",
                            (
                                b"default-src 'self'; script-src 'self'; "
                                b"style-src 'self'; connect-src 'self'; media-src 'self' blob:; "
                                b"object-src 'none'; frame-ancestors 'none'; base-uri 'none'"
                            ),
                        ),
                    ]
                )
            await send(message)

        async def error(status, detail, extra_headers=None):
            response = JSONResponse({"detail": detail}, status_code=status, headers=extra_headers)
            await response(scope, receive, safe_send)

        headers = {k.lower(): v for k, v in scope["headers"]}
        if scope["path"].startswith("/v1/"):
            expected = ("Bearer " + self.settings.api_key).encode()
            if not hmac.compare_digest(headers.get(b"authorization", b""), expected):
                return await error(401, "Missing or invalid Bearer API key")
        quota = self.quotas.get((scope["method"], scope["path"]))
        if quota is not None:
            limit, timestamps = quota
            now = time.monotonic()
            while timestamps and timestamps[0] <= now - 60:
                timestamps.popleft()
            if len(timestamps) >= limit:
                retry = max(1, math.ceil(60 - (now - timestamps[0])))
                return await error(
                    429, "API rate limit exceeded; retry later", {"Retry-After": str(retry)}
                )
            # No await between check and admission; even invalid authenticated uploads count.
            timestamps.append(now)
        if scope["method"] != "POST" or scope["path"] != "/v1/audio/transcriptions":
            return await self.app(scope, receive, safe_send)
        if self.cpu_lock.locked():
            return await error(429, "CPU is busy; retry after the current request")
        async with self.cpu_lock:
            body = bytearray()
            try:
                async with asyncio.timeout(30):
                    while True:
                        message = await receive()
                        if message["type"] == "http.disconnect":
                            return
                        body.extend(message.get("body", b""))
                        if len(body) > self.settings.max_upload_bytes:
                            return await error(413, "Multipart request exceeds 16 MiB")
                        if not message.get("more_body", False):
                            break
            except TimeoutError:
                return await error(408, "Upload exceeded 30 seconds")
            sent = False

            async def buffered_receive():
                nonlocal sent
                if not sent:
                    sent = True
                    return {"type": "http.request", "body": bytes(body), "more_body": False}
                return await receive()

            return await self.app(scope, buffered_receive, safe_send)


def create_app(settings: Settings, engine_factory=None) -> FastAPI:
    actual_model = "qwen3-asr-1.7b" if settings.backend == "qwen3" else MODEL
    provider = "cuda:0" if settings.backend == "qwen3" else "cpu"
    if engine_factory is None:
        if settings.backend == "qwen3":
            from qwen_engine import Qwen3Engine

            engine_factory = Qwen3Engine
        else:
            engine_factory = SenseVoiceEngine
    cpu_lock = asyncio.Lock()
    ws_count = 0

    @asynccontextmanager
    async def lifespan(app):
        app.state.engine = await run_in_threadpool(engine_factory, settings)
        yield

    app = FastAPI(
        title="Private speech transcription",
        lifespan=lifespan,
        docs_url=None,
        redoc_url=None,
        openapi_url=None,
    )
    app.add_middleware(Guard, settings=settings, cpu_lock=cpu_lock)
    app.mount("/static", StaticFiles(directory=ROOT / "web", check_dir=False), name="static")

    @app.get("/")
    async def index():
        return FileResponse(ROOT / "web" / "index.html")

    @app.get("/healthz")
    async def health():
        return {"status": "ok", "model": actual_model, "provider": provider}

    @app.get("/v1/models")
    async def models():
        ids = [actual_model] if actual_model == MODEL else [actual_model, MODEL]
        return {
            "object": "list",
            "data": [{"id": id_, "object": "model", "owned_by": "local"} for id_ in ids],
            "active_model": actual_model,
            "aliases": {MODEL: actual_model} if actual_model != MODEL else {},
        }

    @app.post("/v1/audio/transcriptions")
    async def transcribe(request: Request):
        async with request.form(max_files=1, max_fields=6, max_part_size=4096) as form:
            if len(form.getlist("file")) != 1 or not isinstance(form.get("file"), UploadFile):
                raise HTTPException(400, "Exactly one multipart audio file is required")
            allowed = {"file", "model", "response_format", "language", "prompt"}
            if set(form) - allowed:
                raise HTTPException(400, "Unsupported form field")
            if any(len(form.getlist(k)) != 1 for k in form):
                raise HTTPException(400, "Duplicate form fields are not supported")
            # Keep the old client model ID as an alias; report the real backend in responses.
            if form.get("model", MODEL) not in {MODEL, actual_model}:
                raise HTTPException(400, f"Available model={actual_model}; alias={MODEL}")
            if form.get("language", "auto") not in ("auto", ""):
                raise HTTPException(
                    400, "This service uses language=auto for mixed-language speech"
                )
            response_format = form.get("response_format", "json")
            if response_format not in ("json", "text", "verbose_json"):
                raise HTTPException(400, "response_format must be json, text or verbose_json")
            if response_format == "verbose_json" and getattr(request.app.state.engine, "speakers", None) is None:
                raise HTTPException(503, "Speaker models are not installed; run ./asrctl setup")
            # Vocabulary hint (names, jargon) for the model; plain text, never instructions.
            prompt = form.get("prompt", "")
            if not isinstance(prompt, str) or len(prompt) > MAX_PROMPT_CHARS:
                raise HTTPException(400, f"prompt must be text of at most {MAX_PROMPT_CHARS} characters")
            data = await form["file"].read()
        args = (data, prompt) if prompt else (data,)
        # verbose_json adds a speaker voiceprint ("embedding", unit vector or null) to each segment.
        kwargs = {"speakers": True} if response_format == "verbose_json" else {}
        result = await run_in_threadpool(request.app.state.engine.transcribe, *args, **kwargs)
        if response_format == "text":
            return PlainTextResponse(result["text"])
        return result

    @app.websocket("/v1/audio/stream")
    async def stream(ws: WebSocket):
        nonlocal ws_count
        origin = ws.headers.get("origin")
        if origin:
            try:
                if urlsplit(origin).netloc != ws.headers.get("host"):
                    return await ws.close(code=1008)
            except ValueError:
                return await ws.close(code=1008)
        if ws_count >= settings.max_ws_connections:
            return await ws.close(code=1013)
        ws_count += 1
        try:
            await ws.accept()
            try:
                raw = await asyncio.wait_for(ws.receive_text(), timeout=10)
                if len(raw) > 1024:
                    return await ws.close(code=1008)
                hello = json.loads(raw)
                if (
                    not isinstance(hello, dict)
                    or hello.get("type") != "start"
                    or not valid_token(hello.get("token", ""), settings.api_key)
                ):
                    return await ws.close(code=1008)
            except (TimeoutError, ValueError, KeyError, RuntimeError):
                return await ws.close(code=1008)
            async with cpu_lock:
                session = await run_in_threadpool(app.state.engine.new_session)
            await ws.send_json(
                {
                    "type": "Ready",
                    "sample_rate": RATE,
                    "format": "pcm_s16le",
                    "channels": 1,
                    "max_chunk_bytes": 65536,
                }
            )
            while True:
                try:
                    message = await asyncio.wait_for(ws.receive(), timeout=90)
                except TimeoutError:
                    return await ws.close(code=1008, reason="Idle timeout")
                if message["type"] == "websocket.disconnect":
                    return
                final = False
                if message.get("bytes") is not None:
                    data = message["bytes"]
                    if not data or len(data) > 65536 or len(data) % 2:
                        return await ws.close(code=1009, reason="Send aligned PCM16 chunks <=64KiB")
                    samples = np.frombuffer(data, dtype="<i2").astype(np.float32) / 32768.0
                else:
                    raw = message.get("text", "")
                    if len(raw) > 1024:
                        return await ws.close(code=1008)
                    try:
                        control = json.loads(raw)
                    except ValueError:
                        return await ws.close(code=1008)
                    if not isinstance(control, dict) or control.get("type") != "CloseStream":
                        return await ws.close(code=1008, reason="Expected CloseStream")
                    final = True
                    samples = np.empty(0, dtype=np.float32)
                async with cpu_lock:
                    segments = await run_in_threadpool(session.feed, samples, final)
                if segments:
                    await ws.send_json({"type": "Results", "segments": segments, "is_final": True})
                if final:
                    await ws.send_json({"type": "Closed"})
                    return await ws.close(code=1000)
        except WebSocketDisconnect:
            pass
        finally:
            ws_count -= 1

    return app
