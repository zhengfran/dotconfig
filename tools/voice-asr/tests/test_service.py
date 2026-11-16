import asyncio
import io
import json
import threading
import wave
from dataclasses import replace
from types import SimpleNamespace

import numpy as np
import pytest
from fastapi import HTTPException
from fastapi.testclient import TestClient

import voice_asr
from voice_asr import Settings, create_app, decode_audio, valid_token

KEY = "unit-test-token-" * 4
AUTH = {"Authorization": "Bearer " + KEY}
SETTINGS = Settings(api_key=KEY)


def wav_bytes(seconds=0.1, rate=16000, channels=1):
    with io.BytesIO() as out:
        with wave.open(out, "wb") as f:
            f.setparams((channels, 2, rate, 0, "NONE", "not compressed"))
            f.writeframes(np.zeros(int(seconds * rate) * channels, dtype="<i2").tobytes())
        return out.getvalue()


class DummySession:
    def feed(self, samples, final=False):
        return [{"text": "结束" if final else "你好 hello", "start": 0.0, "end": 0.5}]


class DummyEngine:
    def __init__(self, settings):
        self.settings = settings

    def new_session(self):
        return DummySession()

    def transcribe(self, data):
        samples = decode_audio(data, self.settings.max_audio_seconds)
        return {
            "text": "你好 hello",
            "model": "sensevoice-small",
            "duration": len(samples) / 16000,
            "processing_seconds": 0.01,
            "segments": [{"text": "你好 hello", "start": 0.0, "end": 0.1}],
        }


@pytest.fixture
def client():
    with TestClient(create_app(SETTINGS, DummyEngine)) as c:
        yield c


def post(client, **fields):
    return client.post(
        "/v1/audio/transcriptions",
        headers=AUTH,
        files={"file": ("test.wav", wav_bytes(), "audio/wav")},
        data=fields,
    )


def test_settings_reject_unsafe_keys():
    for key in ["", "short", "中" * 32]:
        with pytest.raises(ValueError):
            Settings(api_key=key)
    with pytest.raises(ValueError):
        Settings(api_key=KEY, threads=0)


@pytest.mark.parametrize(
    "field,value",
    [
        ("transcriptions_per_minute", 0),
        ("transcriptions_per_minute", 601),
        ("models_per_minute", 0),
        ("models_per_minute", 6001),
    ],
)
def test_settings_reject_unsafe_quotas(field, value):
    with pytest.raises(ValueError):
        replace(SETTINGS, **{field: value})


def test_settings_read_rate_limits(monkeypatch):
    monkeypatch.setenv("ASR_API_KEY", KEY)
    monkeypatch.setenv("ASR_TRANSCRIPTIONS_PER_MINUTE", "12")
    monkeypatch.setenv("ASR_MODELS_PER_MINUTE", "50")
    settings = Settings.from_env()
    assert settings.transcriptions_per_minute == 12
    assert settings.models_per_minute == 50


def test_authenticated_quotas_expire_and_are_independent(monkeypatch):
    clock = [1000.0]
    monkeypatch.setattr(voice_asr, "time", SimpleNamespace(monotonic=lambda: clock[0]))
    settings = replace(SETTINGS, transcriptions_per_minute=1, models_per_minute=1)
    with TestClient(create_app(settings, DummyEngine)) as c:
        # Failed authentication must not consume the real user's quota.
        for _ in range(3):
            assert c.get("/v1/models").status_code == 401
            assert c.post("/v1/audio/transcriptions", content=b"bad").status_code == 401
        assert c.get("/v1/models", headers=AUTH).status_code == 200
        assert post(c).status_code == 200
        for response in [c.get("/v1/models", headers=AUTH), post(c)]:
            assert response.status_code == 429
            assert response.headers["retry-after"] == "60"
            assert response.headers["cache-control"] == "no-store"
        assert c.get("/").status_code == 200
        assert c.get("/healthz").status_code == 200
        clock[0] += 59.1
        assert c.get("/v1/models", headers=AUTH).headers["retry-after"] == "1"
        clock[0] += 0.9
        assert c.get("/v1/models", headers=AUTH).status_code == 200
        assert post(c).status_code == 200


def test_rate_limit_rejects_before_receiving_upload():
    settings = replace(SETTINGS, transcriptions_per_minute=1)
    guard = voice_asr.Guard(None, settings, asyncio.Lock())
    guard.quotas[("POST", "/v1/audio/transcriptions")][1].append(voice_asr.time.monotonic())
    messages = []

    async def receive():
        raise AssertionError("Rate-limited request body must not be read")

    async def send(message):
        messages.append(message)

    asyncio.run(
        guard(
            {
                "type": "http",
                "path": "/v1/audio/transcriptions",
                "method": "POST",
                "headers": [(b"authorization", ("Bearer " + KEY).encode())],
            },
            receive,
            send,
        )
    )
    assert messages[0]["status"] == 429


def test_invalid_authenticated_uploads_also_consume_quota():
    with TestClient(create_app(replace(SETTINGS, transcriptions_per_minute=1), DummyEngine)) as c:
        assert c.post("/v1/audio/transcriptions", headers=AUTH, content=b"bad").status_code == 400
        assert post(c).status_code == 429


def test_token_types():
    assert valid_token(KEY, KEY)
    assert not valid_token("wrong", KEY)
    assert not valid_token(None, KEY)
    assert not valid_token("中", KEY)


def test_health_and_static(client):
    assert client.get("/healthz").json()["provider"] == "cpu"
    for path in ["/", "/static/app.js", "/static/style.css"]:
        response = client.get(path)
        assert response.status_code == 200
        assert response.headers["cache-control"] == "no-store"
        assert "frame-ancestors 'none'" in response.headers["content-security-policy"]
    assert client.get("/static/../.env").status_code == 404
    assert client.get("/docs").status_code == 404
    assert client.get("/openapi.json").status_code == 404


@pytest.mark.parametrize(
    "headers", [{}, {"Authorization": "Bearer wrong"}, {"Authorization": "Basic " + KEY}]
)
def test_auth_before_upload(client, headers):
    assert (
        client.post("/v1/audio/transcriptions", headers=headers, content=b"bad").status_code == 401
    )
    assert client.get("/v1/models", headers=headers).status_code == 401


def test_model_list(client):
    assert client.get("/v1/models", headers=AUTH).json()["data"][0]["id"] == "sensevoice-small"


def test_transcribe_json(client):
    response = post(client, model="sensevoice-small", response_format="json")
    assert response.status_code == 200
    assert response.json()["text"] == "你好 hello"
    assert response.json()["segments"]


def test_transcribe_text(client):
    response = post(client, response_format="text")
    assert response.status_code == 200
    assert response.text == "你好 hello"
    assert response.headers["content-type"].startswith("text/plain")


@pytest.mark.parametrize(
    "fields",
    [
        {"model": "qwen"},
        {"response_format": "srt"},
        {"language": "zh"},
        {"prompt": "x" * 1001},
        {"temperature": "0"},
    ],
)
def test_reject_unimplemented_options(client, fields):
    assert post(client, **fields).status_code == 400


def test_empty_and_invalid_audio(client):
    for data in [b"", b"not audio"]:
        r = client.post("/v1/audio/transcriptions", headers=AUTH, files={"file": ("x.wav", data)})
        assert r.status_code == 400
    assert (
        client.post("/v1/audio/transcriptions", headers=AUTH, data={"model": "x"}).status_code
        == 400
    )


def test_reject_duplicate_field(client):
    files = [
        ("file", ("a.wav", wav_bytes())),
        ("model", (None, "sensevoice-small")),
        ("model", (None, "sensevoice-small")),
    ]
    assert client.post("/v1/audio/transcriptions", headers=AUTH, files=files).status_code == 400


def test_request_size_limit():
    with TestClient(create_app(replace(SETTINGS, max_upload_bytes=100), DummyEngine)) as c:
        assert post(c).status_code == 413


def test_chunked_request_size_limit():
    async def check():
        app = create_app(replace(SETTINGS, max_upload_bytes=100), DummyEngine)
        events = iter(
            [
                {"type": "http.request", "body": b"a" * 60, "more_body": True},
                {"type": "http.request", "body": b"b" * 60, "more_body": False},
            ]
        )
        sent = []

        async def receive():
            return next(events)

        async def send(event):
            sent.append(event)

        scope = {
            "type": "http",
            "method": "POST",
            "path": "/v1/audio/transcriptions",
            "headers": [(b"authorization", ("Bearer " + KEY).encode())],
        }
        await app(scope, receive, send)
        assert sent[0]["status"] == 413

    asyncio.run(check())


def test_decode_resamples_stereo():
    assert len(decode_audio(wav_bytes(0.25, 48000, 2), 60)) == 4000


def test_decode_rejects_overlong():
    with pytest.raises(HTTPException) as e:
        decode_audio(wav_bytes(1.1), 1)
    assert e.value.status_code == 413


def test_decode_does_not_open_external_references():
    playlist = b"#EXTM3U\n#EXTINF:1,\nfile:///etc/passwd\n"
    with pytest.raises(HTTPException) as e:
        decode_audio(playlist, 60)
    assert e.value.status_code == 400


def test_busy_request_rejected():
    entered, release = threading.Event(), threading.Event()

    class SlowEngine(DummyEngine):
        def transcribe(self, data):
            entered.set()
            assert release.wait(5)
            return super().transcribe(data)

    with TestClient(create_app(SETTINGS, SlowEngine)) as c:
        result = []
        worker = threading.Thread(target=lambda: result.append(post(c)))
        worker.start()
        try:
            assert entered.wait(5)
            assert post(c).status_code == 429
            assert c.get("/healthz").status_code == 200
        finally:
            release.set()
            worker.join(5)
        assert result[0].status_code == 200


@pytest.mark.parametrize(
    "hello", [{"type": "start", "token": "bad"}, [], None, {"type": "start", "token": None}]
)
def test_websocket_rejects_auth(client, hello):
    with client.websocket_connect("/v1/audio/stream") as ws:
        ws.send_json(hello)
        assert ws.receive()["code"] == 1008


def test_websocket_binary_before_auth(client):
    with client.websocket_connect("/v1/audio/stream") as ws:
        ws.send_bytes(b"xx")
        assert ws.receive()["code"] == 1008


def test_websocket_pcm_and_flush(client):
    with client.websocket_connect("/v1/audio/stream") as ws:
        ws.send_json({"type": "start", "token": KEY})
        assert ws.receive_json()["format"] == "pcm_s16le"
        ws.send_bytes(b"\0\0" * 512)
        assert ws.receive_json()["segments"][0]["text"] == "你好 hello"
        ws.send_json({"type": "CloseStream"})
        assert ws.receive_json()["segments"][0]["text"] == "结束"
        assert ws.receive_json()["type"] == "Closed"
        assert ws.receive()["code"] == 1000


@pytest.mark.parametrize("data", [b"", b"x", b"\0" * 65538])
def test_websocket_bad_pcm(client, data):
    with client.websocket_connect("/v1/audio/stream") as ws:
        ws.send_json({"type": "start", "token": KEY})
        ws.receive_json()
        ws.send_bytes(data)
        assert ws.receive()["code"] == 1009


def test_websocket_bad_control(client):
    with client.websocket_connect("/v1/audio/stream") as ws:
        ws.send_json({"type": "start", "token": KEY})
        ws.receive_json()
        ws.send_text(json.dumps(["CloseStream"]))
        assert ws.receive()["code"] == 1008


def test_websocket_origin(client):
    from starlette.websockets import WebSocketDisconnect

    with (
        pytest.raises(WebSocketDisconnect) as e,
        client.websocket_connect("/v1/audio/stream", headers={"origin": "https://evil.test"}),
    ):
        pass
    assert e.value.code == 1008
