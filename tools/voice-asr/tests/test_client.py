"""Client authentication tests: fake credentials, no dotenv files or live network."""

import io
import json
import sys
import types
import urllib.error
import urllib.request
from unittest.mock import MagicMock, Mock

import numpy as np
import pytest
import websockets.sync.client
from websockets.datastructures import Headers
from websockets.exceptions import InvalidStatus
from websockets.http11 import Response

import client

ACCESS_HEADERS = {
    "CF-Access-Client-Id": "fake-access-id",
    "CF-Access-Client-Secret": "fake-access-secret",
}


@pytest.fixture(autouse=True)
def isolated_environment(monkeypatch):
    # Never load the project's real .env, including when run outside pytest's shell.
    monkeypatch.setattr(client, "load_dotenv", Mock())
    monkeypatch.setenv("ASR_API_KEY", "fake-asr-key")
    monkeypatch.delenv("CF_ACCESS_CLIENT_ID", raising=False)
    monkeypatch.delenv("CF_ACCESS_CLIENT_SECRET", raising=False)
    monkeypatch.setattr(
        urllib.request.OpenerDirector, "open", Mock(side_effect=AssertionError("network"))
    )
    monkeypatch.setattr(
        websockets.sync.client.socket,
        "create_connection",
        Mock(side_effect=AssertionError("network")),
    )


@pytest.fixture
def recording(tmp_path, monkeypatch):
    path = tmp_path / "audio.wav"
    path.write_bytes(b"fake audio")
    monkeypatch.setattr(sys, "argv", ["client.py", str(path), "--url", "https://asr.example"])
    return path


def enable_access(monkeypatch):
    monkeypatch.setenv("CF_ACCESS_CLIENT_ID", ACCESS_HEADERS["CF-Access-Client-Id"])
    monkeypatch.setenv("CF_ACCESS_CLIENT_SECRET", ACCESS_HEADERS["CF-Access-Client-Secret"])


def mock_upload(monkeypatch):
    response = io.BytesIO(
        json.dumps(
            {"text": "hello", "duration": 1, "processing_seconds": 0.1, "model": "fake"}
        ).encode()
    )
    opener = Mock()
    opener.open.return_value = response
    build = Mock(return_value=opener)
    monkeypatch.setattr(urllib.request, "build_opener", build)
    return build, opener


@pytest.mark.parametrize("access", [False, True])
def test_upload_auth_headers(recording, monkeypatch, capsys, access):
    if access:
        enable_access(monkeypatch)
    build, opener = mock_upload(monkeypatch)
    client.main()
    request = opener.open.call_args.args[0]
    headers = {key.lower(): value for key, value in request.header_items()}
    assert request.full_url == "https://asr.example/v1/audio/transcriptions"
    assert headers["authorization"] == "Bearer fake-asr-key"
    for key, value in ACCESS_HEADERS.items():
        if access:
            assert headers[key.lower()] == value
        else:
            assert key.lower() not in headers
    assert build.call_args.args[0].proxies == {}
    output = capsys.readouterr()
    assert "hello" in output.out
    assert "fake-access" not in output.out + output.err
    assert "fake-asr-key" not in output.out + output.err


@pytest.mark.parametrize("stream", [False, True])
@pytest.mark.parametrize("name", ["CF_ACCESS_CLIENT_ID", "CF_ACCESS_CLIENT_SECRET"])
@pytest.mark.parametrize("other", [None, ""])
def test_unpaired_access_rejected_before_file_or_network(
    recording, monkeypatch, stream, name, other
):
    monkeypatch.setenv(name, "fake-unpaired")
    other_name = "CF_ACCESS_CLIENT_SECRET" if name.endswith("ID") else "CF_ACCESS_CLIENT_ID"
    if other is not None:
        monkeypatch.setenv(other_name, other)
    monkeypatch.setattr(client.Path, "read_bytes", Mock(side_effect=AssertionError("file read")))
    if stream:
        monkeypatch.setattr(sys, "argv", sys.argv + ["--stream"])
    with pytest.raises(SystemExit, match="Set both CF_ACCESS_CLIENT_ID"):
        client.main()


@pytest.mark.parametrize("stream", [False, True])
@pytest.mark.parametrize(
    "origin", ["http://asr.example", "http://100.64.0.1", "http://localhost.evil"]
)
def test_access_rejected_over_remote_plaintext(recording, monkeypatch, stream, origin):
    enable_access(monkeypatch)
    monkeypatch.setattr(
        sys,
        "argv",
        ["client.py", str(recording), "--url", origin] + (["--stream"] if stream else []),
    )
    with pytest.raises(SystemExit, match="require HTTPS"):
        client.main()


@pytest.mark.parametrize("host", ["localhost", "127.0.0.1", "[::1]"])
def test_localhost_http_access_allowed(recording, monkeypatch, host):
    enable_access(monkeypatch)
    monkeypatch.setattr(sys, "argv", ["client.py", str(recording), "--url", f"http://{host}:8765"])
    _, opener = mock_upload(monkeypatch)
    client.main()
    assert (
        opener.open.call_args.args[0].get_header("Cf-access-client-secret") == "fake-access-secret"
    )


def test_plaintext_without_access_preserves_warning(recording, monkeypatch, capsys):
    monkeypatch.setattr(sys, "argv", ["client.py", str(recording), "--url", "http://asr.example"])
    mock_upload(monkeypatch)
    client.main()
    assert "HTTP has no TLS" in capsys.readouterr().err


@pytest.mark.parametrize("access", [False, True])
def test_asr_key_still_required(recording, monkeypatch, access):
    if access:
        enable_access(monkeypatch)
    monkeypatch.delenv("ASR_API_KEY")
    with pytest.raises(SystemExit, match="Set ASR_API_KEY"):
        client.main()


@pytest.mark.parametrize("name", ["CF_ACCESS_CLIENT_ID", "CF_ACCESS_CLIENT_SECRET"])
def test_access_header_injection_rejected(recording, monkeypatch, name):
    enable_access(monkeypatch)
    monkeypatch.setenv(name, "fake\r\nInjected: fake")
    with pytest.raises(SystemExit, match="must not contain newlines"):
        client.main()


@pytest.mark.parametrize("access", [False, True])
@pytest.mark.parametrize(
    "origin,scheme", [("https://asr.example", "wss"), ("http://localhost:8765", "ws")]
)
def test_stream_auth_is_handshake_headers_and_independent_start_token(
    recording, monkeypatch, access, origin, scheme
):
    if access:
        enable_access(monkeypatch)
    monkeypatch.setattr(sys, "argv", ["client.py", str(recording), "--url", origin, "--stream"])
    decoder = Mock(return_value=np.zeros(1600, dtype=np.float32))
    monkeypatch.setitem(sys.modules, "voice_asr", types.SimpleNamespace(decode_audio=decoder))
    ws = MagicMock()
    ws.recv.side_effect = [json.dumps({"type": "Ready"}), json.dumps({"type": "Closed"})]
    connect = MagicMock()
    connect.return_value.__enter__.return_value = ws
    monkeypatch.setattr(websockets.sync.client, "connect", connect)
    client.main()
    args, kwargs = connect.call_args
    assert args == (origin.replace(origin.split(":")[0], scheme, 1) + "/v1/audio/stream",)
    assert kwargs["additional_headers"] == (ACCESS_HEADERS if access else {})
    assert kwargs["proxy"] is None
    assert json.loads(ws.send.call_args_list[0].args[0]) == {
        "type": "start",
        "token": "fake-asr-key",
    }
    assert ws.send.call_args_list[1].args[0] == bytes(3200)
    assert json.loads(ws.send.call_args_list[-1].args[0]) == {"type": "CloseStream"}


@pytest.mark.parametrize("code", [301, 302, 303, 307, 308])
def test_upload_redirect_never_replayed(recording, monkeypatch, code):
    enable_access(monkeypatch)
    # Exercise the real opener / redirect machinery, replacing only HTTPS transport.
    requests = []

    class FakeHTTPS(urllib.request.HTTPSHandler):
        def https_open(self, request):
            requests.append(request)
            response = urllib.response.addinfourl(
                io.BytesIO(b""),
                Headers({"Location": "https://other.example/steal"}),
                request.full_url,
                code,
            )
            response.msg = "Redirect"
            return response

    build_opener = urllib.request.build_opener
    monkeypatch.setattr(
        urllib.request, "build_opener", lambda *handlers: build_opener(*handlers, FakeHTTPS())
    )
    # The fixture blocks all opener.open calls; restore the original for this fake transport.
    monkeypatch.setattr(urllib.request.OpenerDirector, "open", ORIGINAL_OPENER_OPEN)
    with pytest.raises(SystemExit, match=f"Service returned HTTP {code}"):
        client.main()
    assert len(requests) == 1
    assert requests[0].host == "asr.example"


ORIGINAL_OPENER_OPEN = urllib.request.OpenerDirector.open


@pytest.mark.parametrize("code", [301, 302, 303, 307, 308])
def test_sync_websocket_redirect_is_not_followed(monkeypatch, code):
    # Regression against dependency changes: real sync connect must not retry a 3xx.
    create_socket = Mock(return_value=MagicMock())
    monkeypatch.setattr(websockets.sync.client.socket, "create_connection", create_socket)
    connection = MagicMock()
    connection.handshake.side_effect = InvalidStatus(
        Response(code, "Redirect", Headers({"Location": "wss://other.example/steal"}))
    )
    factory = Mock(return_value=connection)
    with pytest.raises(InvalidStatus):
        websockets.sync.client.connect(
            "ws://localhost:8765/v1/audio/stream",
            additional_headers=ACCESS_HEADERS,
            proxy=None,
            create_connection=factory,
        )
    assert create_socket.call_count == 1
    assert factory.call_count == 1
    connection.handshake.assert_called_once()
    connection.close_socket.assert_called_once()
