"""Backend selection and compatibility without GPU/model dependencies."""

from dataclasses import replace

import pytest
from fastapi.testclient import TestClient
from test_service import AUTH, SETTINGS, DummyEngine, post

import qwen_engine
from voice_asr import MODEL, create_app


class DummyQwen(DummyEngine):
    def transcribe(self, data):
        result = super().transcribe(data)
        result["model"] = "qwen3-asr-1.7b"
        return result


def test_qwen_is_selected_and_old_model_name_remains_an_alias(monkeypatch):
    monkeypatch.setattr(qwen_engine, "Qwen3Engine", DummyQwen)
    with TestClient(create_app(replace(SETTINGS, backend="qwen3"))) as client:
        assert client.get("/healthz").json() == {
            "status": "ok",
            "model": "qwen3-asr-1.7b",
            "provider": "cuda:0",
        }
        assert client.get("/v1/models").status_code == 401
        models = client.get("/v1/models", headers=AUTH).json()
        assert models["active_model"] == "qwen3-asr-1.7b"
        assert models["aliases"] == {MODEL: "qwen3-asr-1.7b"}
        assert {m["id"] for m in models["data"]} == {MODEL, "qwen3-asr-1.7b"}
        for model in (MODEL, "qwen3-asr-1.7b"):
            response = post(client, model=model)
            assert response.status_code == 200
            assert response.json()["model"] == "qwen3-asr-1.7b"
        assert post(client, model="unavailable").status_code == 400
        assert post(client, model=MODEL, prompt="x" * 1001).status_code == 400
        assert client.post("/v1/audio/transcriptions", content=b"bad").status_code == 401


def test_unknown_backend_is_rejected():
    with pytest.raises(ValueError, match="backend"):
        replace(SETTINGS, backend="arbitrary-import")


def test_cpu_backend_does_not_import_or_initialize_qwen(monkeypatch):
    def forbidden(settings):
        raise AssertionError("GPU engine must not be initialized")

    monkeypatch.setattr(qwen_engine, "Qwen3Engine", forbidden)
    with TestClient(create_app(SETTINGS, DummyEngine)) as client:
        assert client.get("/healthz").json()["provider"] == "cpu"
        assert post(client, model="qwen3-asr-1.7b").status_code == 400
