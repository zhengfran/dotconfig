"""No live Cloudflare operations or real credentials in these tests."""

import hashlib
import os
from unittest.mock import Mock

import pytest

import cloudflare_tunnel as tunnel


@pytest.mark.parametrize("token", ["", "short", "x" * 32 + " space", "密" * 40])
def test_bad_token(token):
    with pytest.raises(ValueError):
        tunnel.validate_token(token)


def test_token_validation():
    assert tunnel.validate_token(" " + "fake-token" * 5 + "\n") == "fake-token" * 5


def test_token_file_permissions_and_symlink(tmp_path):
    token = tmp_path / "fake-token"
    token.write_text("fake-only")
    token.chmod(0o644)
    with pytest.raises(ValueError):
        tunnel.check_token_file(token)
    token.chmod(0o600)
    tunnel.check_token_file(token)
    link = tmp_path / "fake-link"
    link.symlink_to(token)
    with pytest.raises(ValueError):
        tunnel.check_token_file(link)


def test_clean_environment(monkeypatch):
    monkeypatch.setenv("TUNNEL_TOKEN", "fake-do-not-use")
    monkeypatch.setenv("TUNNEL_LOGLEVEL", "debug")
    monkeypatch.setenv("CLOUDFLARED_TEST", "fake")
    monkeypatch.setenv("KEEP_TEST", "keep")
    env = tunnel.clean_environment()
    assert not any(key.startswith(("TUNNEL_", "CLOUDFLARED_")) for key in env)
    assert env["KEEP_TEST"] == "keep"


def test_run_command_and_hash_check(tmp_path, monkeypatch):
    binary = tmp_path / "fake-binary"
    binary.write_bytes(b"fake binary")
    token = tmp_path / "fake-token"
    token.write_text("fake token")
    token.chmod(0o600)
    monkeypatch.setattr(tunnel, "BINARY", binary)
    monkeypatch.setattr(tunnel, "TOKEN_FILE", token)
    monkeypatch.setattr(tunnel, "BINARY_SHA256", hashlib.sha256(binary.read_bytes()).hexdigest())
    command = tunnel.run_command()
    assert command[-2:] == ["--token-file", str(token)]
    assert "--disable-path-normalization=false" in command
    assert "fake token" not in " ".join(command)
    binary.write_bytes(b"corrupt")
    with pytest.raises(ValueError):
        tunnel.run_command()


def test_configure_requires_interactive_tty(monkeypatch):
    monkeypatch.setattr(tunnel.sys.stdin, "isatty", lambda: False)
    with pytest.raises(ValueError):
        tunnel.configure()


def test_configure_exclusive_and_private(tmp_path, monkeypatch, capsys):
    token_file = tmp_path / "ignored/fake-token"
    monkeypatch.setattr(tunnel, "TOKEN_FILE", token_file)
    monkeypatch.setattr(tunnel.sys.stdin, "isatty", lambda: True)
    secret = "fake-only-credential-" * 3
    reader = Mock(return_value=secret)
    monkeypatch.setattr(tunnel.getpass, "getpass", reader)
    tunnel.configure()
    assert token_file.read_text() == secret + "\n"
    assert os.stat(token_file).st_mode & 0o777 == 0o600
    assert secret not in capsys.readouterr().out
    with pytest.raises(ValueError):
        tunnel.configure()
    assert reader.call_count == 1
