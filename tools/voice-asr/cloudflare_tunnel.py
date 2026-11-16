"""Run the project's pinned, remotely managed Cloudflare Tunnel without exposing its token."""

from __future__ import annotations

import argparse
import getpass
import hashlib
import os
import stat
import sys
import urllib.error
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent
BINARY = ROOT / ".runtime/cloudflared/cloudflared"
TOKEN_FILE = ROOT / ".runtime/cloudflared/tunnel-token"
BINARY_SHA256 = "51f7c68b57ed7269164075d7e789efce5b59355982f06392deeb037d982a51fd"
ORIGIN = "http://127.0.0.1:8765"


def validate_token(token: str) -> str:
    token = token.strip()
    if len(token) < 32 or not token.isascii() or any(c.isspace() for c in token):
        raise ValueError("请输入 Dashboard 提供的完整 Tunnel Token，不是安装命令或 Access Token。")
    return token


def check_token_file(path: Path) -> None:
    metadata = path.lstat()
    if not stat.S_ISREG(metadata.st_mode) or stat.S_IMODE(metadata.st_mode) != 0o600:
        raise ValueError("Tunnel token 必须是权限为 0600 的普通文件，不能是符号链接。")
    if metadata.st_uid != os.getuid():
        raise ValueError("Tunnel token 文件必须属于当前用户。")


def configure() -> None:
    if not sys.stdin.isatty():
        raise ValueError("请在自己的交互终端执行，密钥不能经聊天、命令行参数或管道提交。")
    if TOKEN_FILE.exists() or TOKEN_FILE.is_symlink():
        raise ValueError("Token 文件已存在；为避免覆盖凭据，本命令不自动替换它。")
    token = validate_token(getpass.getpass("粘贴 Tunnel Token（隐藏输入，不是整个安装命令）："))
    TOKEN_FILE.parent.mkdir(parents=True, exist_ok=True)
    TOKEN_FILE.parent.chmod(0o700)
    fd = os.open(TOKEN_FILE, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "w", encoding="ascii") as output:
        output.write(token + "\n")
    print("Tunnel Token 已写入忽略跟踪的 0600 文件，未显示其内容。")


def run_command() -> list[str]:
    if hashlib.sha256(BINARY.read_bytes()).hexdigest() != BINARY_SHA256:
        raise ValueError("cloudflared SHA256 不匹配，请停止并重新核查官方发行文件。")
    check_token_file(TOKEN_FILE)
    return [
        str(BINARY),
        "tunnel",
        "--config",
        str(ROOT / "cloudflared.yml"),
        "run",
        "--disable-path-normalization=false",
        "--token-file",
        str(TOKEN_FILE),
    ]


def clean_environment() -> dict[str, str]:
    # Prevent environment overrides from selecting another token or enabling header logging.
    return {
        name: value
        for name, value in os.environ.items()
        if not name.startswith(("TUNNEL_", "CLOUDFLARED_"))
    }


def check_origin() -> None:
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with opener.open(ORIGIN + "/healthz", timeout=5) as response:
        if response.status != 200:
            raise ValueError("本机转写服务尚未就绪。")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=("configure", "run", "check"))
    args = parser.parse_args()
    try:
        if args.command == "configure":
            configure()
        else:
            command = run_command()
            check_origin()
            if args.command == "check":
                print(
                    "本机 origin、cloudflared 校验和及凭据权限正常；未验证 Cloudflare 授权或公网入口。"
                )
            else:
                print("启动 Tunnel；请先确认 Access 已保护整个域名。", flush=True)
                os.execve(command[0], command, clean_environment())
    except (OSError, ValueError, urllib.error.URLError):
        # Network and subprocess messages may contain sensitive data; do not echo them.
        print(
            "Tunnel 未启动：检查本机服务、官方 binary 校验和、0600 Token 文件，"
            "首次请在自己的终端执行 ./tunnelctl configure。",
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
