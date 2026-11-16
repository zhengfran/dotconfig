"""Download the pinned official Qwen model; verify every asset before activation."""

import json
import shutil
import urllib.request

from manage import ROOT, checksum

REVISION = "7278e1e70fe206f11671096ffdd38061171dd6e5"
BASE = f"https://huggingface.co/Qwen/Qwen3-ASR-1.7B/resolve/{REVISION}/"
# Git blob SHA1 for ordinary assets; SHA256 for LFS weight files.
ASSETS = {
    "README.md": ("git", "3a67d43f21febda213ff36efdb60ef10019af7f3"),
    "chat_template.json": ("git", "c44736493efd71ec96218cc626904698cdb13235"),
    "config.json": ("git", "2bc16c9d4ca08963715cfb94d879799b9adbd0e9"),
    "generation_config.json": ("git", "7382a4d347c0a865b76bb1b8277f66a5ac312854"),
    "merges.txt": ("git", "31349551d90c7606f325fe0f11bbb8bd5fa0d7c7"),
    "model-00001-of-00002.safetensors": (
        "sha256",
        "a4cd1f1a04d90b757dc7f7dd26254e69a013b19e80efe590a83c6a3bde8608d6",
    ),
    "model-00002-of-00002.safetensors": (
        "sha256",
        "6e0b9d9e09e2e0238e7ef3cc8a484ab387e91b90f1900bedf88bc92d7929ccfc",
    ),
    "model.safetensors.index.json": ("git", "1048a4eb4f21fef9aea06d8568a784b2b5595689"),
    "preprocessor_config.json": ("git", "8f7f07346466d5d494ec0d4969d1c3d0190eed72"),
    "tokenizer_config.json": ("git", "b93109843922a40c6654c5449d3bf95372267c66"),
    "vocab.json": ("git", "4783fe10ac3adce15ac8f358ef5462739852c569"),
}


def download() -> None:
    root = ROOT / "models" / "qwen3-asr-1.7b"
    if root.is_symlink() or not root.resolve().is_relative_to(ROOT / "models"):
        raise RuntimeError("Unsafe Qwen model directory")
    root.mkdir(parents=True, exist_ok=True)
    for name, (kind, expected) in ASSETS.items():
        target = root / name
        partial = root / (name + ".part")
        for path in (target, partial):
            if path.is_symlink() or not path.resolve().is_relative_to(root):
                raise RuntimeError("Unsafe Qwen asset path")
        if target.exists() and checksum(target, kind) == expected:
            print(f"Verified Qwen {name}", flush=True)
            continue
        print(f"Downloading Qwen {name}", flush=True)
        with urllib.request.urlopen(BASE + name, timeout=120) as src, partial.open("wb") as dst:
            shutil.copyfileobj(src, dst, length=1024 * 1024)
        if checksum(partial, kind) != expected:
            raise RuntimeError(f"Qwen checksum mismatch: {name}")
        partial.replace(target)
    # Ready marker is written only after all exact revision assets were validated.
    marker = root / "verified-revision.json"
    if marker.is_symlink():
        raise RuntimeError("Unsafe Qwen ready marker")
    marker.write_text(json.dumps({"revision": REVISION, "repo": "Qwen/Qwen3-ASR-1.7B"}))
    print("Pinned Qwen model verified; GPU service has not been started.", flush=True)


if __name__ == "__main__":
    download()
