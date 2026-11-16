"""Send a recording to the private service; no third-party API or cloud account."""

import argparse
import json
import os
import secrets
import sys
import urllib.error
import urllib.request
from pathlib import Path
from urllib.parse import urlsplit, urlunsplit

from dotenv import load_dotenv


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("file", type=Path)
    parser.add_argument("--url", default="http://127.0.0.1:8765")
    parser.add_argument("--stream", action="store_true", help="Send decoded PCM via WebSocket")
    args = parser.parse_args()
    load_dotenv(Path(__file__).resolve().parent / ".env", override=False)
    key = os.environ.get("ASR_API_KEY")
    if not key:
        raise SystemExit("Set ASR_API_KEY in your environment (do not put it in the URL).")
    access_id = os.environ.get("CF_ACCESS_CLIENT_ID")
    access_secret = os.environ.get("CF_ACCESS_CLIENT_SECRET")
    if bool(access_id) != bool(access_secret):
        raise SystemExit("Set both CF_ACCESS_CLIENT_ID and CF_ACCESS_CLIENT_SECRET, or neither.")
    access_headers = {}
    if access_id and access_secret:
        if any(c in access_id + access_secret for c in "\r\n"):
            raise SystemExit("Cloudflare Access credentials must not contain newlines.")
        access_headers = {
            "CF-Access-Client-Id": access_id,
            "CF-Access-Client-Secret": access_secret,
        }
    url = args.url.rstrip("/")
    parts = urlsplit(url)
    if parts.scheme not in ("http", "https") or not parts.netloc or parts.username:
        raise SystemExit("Use an http(s) URL without credentials, query parameters or fragment.")
    if parts.query or parts.fragment or parts.path:
        raise SystemExit("Use only the server origin, e.g. http://127.0.0.1:8765")
    if parts.scheme == "http" and parts.hostname not in ("127.0.0.1", "localhost", "::1"):
        if access_headers:
            raise SystemExit("Cloudflare Access credentials require HTTPS outside localhost.")
        print(
            "HTTP has no TLS; use only inside your encrypted Tailscale/SSH network.",
            file=sys.stderr,
        )
    data = args.file.read_bytes()
    if len(data) > 15 * 1024 * 1024:
        raise SystemExit("File exceeds 15 MiB client limit; split the recording first.")
    if args.stream:
        import numpy as np
        from websockets.sync.client import connect

        from voice_asr import decode_audio

        samples = decode_audio(data, 60)
        pcm = (np.clip(samples, -1, 32767 / 32768) * 32768).astype("<i2").tobytes()
        ws_url = urlunsplit(
            ("wss" if parts.scheme == "https" else "ws", parts.netloc, "/v1/audio/stream", "", "")
        )
        # The synchronous client rejects redirects rather than replaying these headers.
        with connect(
            ws_url, additional_headers=access_headers, max_size=1024 * 1024, proxy=None
        ) as ws:
            ws.send(json.dumps({"type": "start", "token": key}))
            if json.loads(ws.recv(timeout=30))["type"] != "Ready":
                raise SystemExit("Server did not accept PCM stream")
            # This file client sends chunks without real-time pacing; it tests the wire protocol.
            for offset in range(0, len(pcm), 3200):
                ws.send(pcm[offset : offset + 3200])
            ws.send(json.dumps({"type": "CloseStream"}))
            while True:
                message = json.loads(ws.recv(timeout=120))
                if message["type"] == "Closed":
                    break
                for segment in message.get("segments", []):
                    print(segment["text"], flush=True)
    else:
        boundary = "voice-asr-" + secrets.token_hex(16)
        body = (
            (
                f'--{boundary}\r\nContent-Disposition: form-data; name="model"\r\n\r\n'
                f"sensevoice-small\r\n--{boundary}\r\n"
                'Content-Disposition: form-data; name="file"; filename="audio"\r\n'
                "Content-Type: application/octet-stream\r\n\r\n"
            ).encode()
            + data
            + f"\r\n--{boundary}--\r\n".encode()
        )
        request = urllib.request.Request(
            url + "/v1/audio/transcriptions",
            data=body,
            headers={
                **access_headers,
                "Authorization": "Bearer " + key,
                "Content-Type": f"multipart/form-data; boundary={boundary}",
            },
        )

        # Never follow redirects with either the ASR key or Access credentials.
        class NoRedirect(urllib.request.HTTPRedirectHandler):
            def redirect_request(self, req, fp, code, msg, headers, newurl):
                return None

        try:
            with urllib.request.build_opener(urllib.request.ProxyHandler({}), NoRedirect).open(
                request, timeout=120
            ) as response:
                result = json.load(response)
        except urllib.error.HTTPError as e:
            raise SystemExit(
                f"Service returned HTTP {e.code}; check key, size or server load."
            ) from e
        print(result["text"])
        print(
            json.dumps({k: result[k] for k in ("duration", "processing_seconds", "model")}),
            file=sys.stderr,
        )


if __name__ == "__main__":
    main()
