"""Local setup and foreground launcher. No system configuration changes."""

import argparse
import hashlib
import os
import secrets
import shutil
import urllib.request
from dataclasses import replace
from pathlib import Path

from dotenv import load_dotenv

ROOT = Path(__file__).resolve().parent
MODELS = ROOT / "models"
REVISION = "2365baeacb507f821a0c8120fcee3d484dba7a07"
BASE = (
    "https://huggingface.co/csukuangfj/"
    f"sherpa-onnx-sense-voice-zh-en-ja-ko-yue-2024-07-17/resolve/{REVISION}/"
)
# SHA256 for LFS assets; Git blob SHA1 for small files from the pinned HF revision.
ASSETS = {
    "model.int8.onnx": (
        BASE + "model.int8.onnx",
        "sha256",
        "c71f0ce00bec95b07744e116345e33d8cbbe08cef896382cf907bf4b51a2cd51",
    ),
    "tokens.txt": (BASE + "tokens.txt", "git", "2cfc92fc2ff26aaa690b7c01fd96b41109413881"),
    "LICENSE": (BASE + "LICENSE", "git", "b5aafcccf5cfd5f7293c710bd6588dc6544eef2b"),
    "test_wavs/zh.wav": (
        BASE + "test_wavs/zh.wav",
        "git",
        "24a2bfc5c039f9d97db2cf1f2461699b582e0a90",
    ),
    "test_wavs/en.wav": (
        BASE + "test_wavs/en.wav",
        "git",
        "6140dfd30ae6ee4e7af07717ca171583150ffcb3",
    ),
    "silero_vad.onnx": (
        "https://github.com/k2-fsa/sherpa-onnx/releases/download/asr-models/silero_vad.onnx",
        "sha256",
        "9e2449e1087496d8d4caba907f23e0bd3f78d91fa552479bb9c23ac09cbb1fd6",
    ),
    # Speaker turns and voiceprints for response_format=verbose_json.
    "diarization/segmentation-3.0.onnx": (
        "https://huggingface.co/csukuangfj/sherpa-onnx-pyannote-segmentation-3-0/resolve/main/model.onnx",
        "sha256",
        "220ad67ca923bef2fa91f2390c786097bf305bceb5e261d4af67b38e938e1079",
    ),
    "diarization/3dspeaker_speech_eres2net_base_sv_zh-cn_3dspeaker_16k.onnx": (
        "https://github.com/k2-fsa/sherpa-onnx/releases/download/speaker-recongition-models/"
        "3dspeaker_speech_eres2net_base_sv_zh-cn_3dspeaker_16k.onnx",
        "sha256",
        "1a331345f04805badbb495c775a6ddffcdd1a732567d5ec8b3d5749e3c7a5e4b",
    ),
}


def checksum(path: Path, kind: str) -> str:
    h = hashlib.sha1() if kind == "git" else hashlib.sha256()
    if kind == "git":
        h.update(f"blob {path.stat().st_size}\0".encode())
    with path.open("rb") as f:
        for block in iter(lambda: f.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def setup() -> None:
    if not shutil.which("ffmpeg"):
        raise SystemExit("ffmpeg is required; install it with your system package manager first.")
    MODELS.mkdir(exist_ok=True)
    for name, (url, kind, expected) in ASSETS.items():
        target = MODELS / name
        target.parent.mkdir(parents=True, exist_ok=True)
        # Refuse downloads through symlinks or outside this project's model directory.
        partial = target.with_name(target.name + ".part")
        for p in (target, partial):
            if p.is_symlink() or not p.resolve().is_relative_to(MODELS.resolve()):
                raise SystemExit(f"Unsafe model path: {p}")
        if target.exists() and checksum(target, kind) == expected:
            print(f"Verified {name}", flush=True)
            continue
        print(f"Downloading {name}", flush=True)
        request = urllib.request.Request(url, headers={"User-Agent": "voice-asr/0.1"})
        with urllib.request.urlopen(request, timeout=120) as source, partial.open("wb") as dest:
            shutil.copyfileobj(source, dest)
        if checksum(partial, kind) != expected:
            raise SystemExit(f"Checksum mismatch for {name}; refusing this download.")
        # Both absolute paths were confined to MODELS above; only replace the intended asset.
        partial.replace(target)
    env = ROOT / ".env"
    try:
        with open(env, "x", opener=lambda p, f: os.open(p, f, 0o600)) as f:
            f.write(f"ASR_API_KEY={secrets.token_urlsafe(32)}\nASR_HOST=127.0.0.1\nASR_PORT=8765\n")
        print("Created private .env (0600); use './asrctl key' locally to view the key.")
    except FileExistsError:
        print("Kept existing .env; no credentials changed.")
    print("Setup complete. All inference stays on this computer.")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["setup", "setup-gpu", "serve", "serve-gpu", "key"])
    parser.add_argument("--host", help="Bind a specific address, e.g. a Tailscale IPv4 address")
    parser.add_argument("--port", type=int)
    args = parser.parse_args()
    load_dotenv(ROOT / ".env", override=False)
    if args.action in ("setup", "setup-gpu"):
        setup()
        if args.action == "setup-gpu":
            from download_qwen import download

            download()
    elif args.action == "key":
        key = os.environ.get("ASR_API_KEY", "")
        if not key:
            raise SystemExit("Run './asrctl setup' first.")
        print(key)
    else:
        import uvicorn

        from voice_asr import Settings, create_app

        settings = replace(
            Settings.from_env(), backend="qwen3" if args.action == "serve-gpu" else "sensevoice"
        )
        uvicorn.run(
            create_app(settings),
            host=args.host or os.environ.get("ASR_HOST", "127.0.0.1"),
            port=args.port or int(os.environ.get("ASR_PORT", "8765")),
            workers=1,
            access_log=False,
            proxy_headers=False,
            ws_max_size=65536,
            ws_max_queue=4,
            limit_concurrency=16,
            timeout_keep_alive=5,
        )


if __name__ == "__main__":
    main()
