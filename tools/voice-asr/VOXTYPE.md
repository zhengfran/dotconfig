# Voxtype → local Qwen ASR

Verified with installed Voxtype **1.1.1** (`voxtype-bin 1.1.1-2`). This integration uses the existing ASR service; it does not manage its process or systemd unit.

## Protocol details

The matching [upstream remote backend](https://github.com/peteonrails/voxtype/blob/v1.1.1/src/transcribe/remote.rs) appends `/v1/audio/transcriptions` to `remote_endpoint` (or `/v1/audio/translations` if translation is enabled). Supply the **base URL only**: `http://127.0.0.1:8765`.

It sends `file`, `model`, and `response_format=json`. With `language="auto"` and `remote_send_auto_language=false`, it omits `language`. An empty `initial_prompt` omits `prompt`, which this service rejects. Keep `translate=false`.

The matching [file transcription handler](https://github.com/peteonrails/voxtype/blob/v1.1.1/src/app/transcribe_file.rs) prints the result to stdout; it does not start microphone capture, type into the focused window, or modify the clipboard.

## Local configuration: applied successfully

The parent session applied this configuration with authorized host access on 2026-11-16. The live configuration and unique backup `~/.config/voxtype/config.toml.pre-qwen-20261116T201541-444f4a` are both mode 0600. **Do not rerun either setup script:** they are retained below only as an implementation record, not as pending setup work. Daemon restart is coordinated separately by the parent session.

### Historical setup procedure (do not rerun)

Originally run from this repository's root. This changes only the live user configuration, creates a unique mode-0600 backup without touching any existing `.bak`, and never prints credentials. The original hotkey, output, microphone, feedback, and other settings are retained; only the audio duration cap is shortened to 55 seconds. The old SenseVoice section is retained as an inactive fallback.

The API key belongs only in the untracked mode-0600 live configuration, **never** in this repository. Do not run `voxtype config`, dump the full configuration, or use verbose diagnostics without checking their credential handling first.

```bash
python - <<'PY'
from pathlib import Path
import datetime, json, os, re, secrets, tomllib

p = Path.home() / '.config/voxtype/config.toml'
original = p.read_text()
old = tomllib.loads(original)
env = Path('tools/voice-asr/.env').read_text()
m = re.search(r'^ASR_API_KEY=(.+)$', env, re.M)
assert m, 'Missing ASR_API_KEY'
key = m.group(1).strip().strip('\"\'')
assert len(key) >= 32, 'Invalid ASR_API_KEY'
assert old['engine'] == 'sensevoice', 'Review changed config before applying'
assert old['audio']['max_duration_secs'] == 60
assert old['whisper']['mode'] == 'local'
assert old['whisper']['language'] == 'en'
assert old['whisper']['translate'] is False
assert 'remote_api_key' not in old['whisper']

s = original.replace('engine = "sensevoice"', 'engine = "whisper"', 1)
s = s.replace('max_duration_secs = 60', 'max_duration_secs = 55', 1)
a = s.index('[whisper]')
b = s.index('\n[output]', a)
w = s[a:b].replace('language = "en"', 'language = "auto"', 1)
w = w.replace('mode = "local"', 'mode = "remote"', 1)
w += ('\nremote_endpoint = "http://127.0.0.1:8765"\n'
      'remote_model = "qwen3-asr-1.7b"\n'
      'remote_timeout_secs = 120\n'
      'remote_send_auto_language = false\n'
      'initial_prompt = ""\n'
      'remote_api_key = ' + json.dumps(key) + '\n')
s = s[:a] + w + s[b:]
new = tomllib.loads(s)
assert new['hotkey'] == old['hotkey']
assert new['output'] == old['output']
assert new['audio'] == dict(old['audio'], max_duration_secs=55)
assert new['engine'] == 'whisper'
assert new['whisper']['mode'] == 'remote'

stamp = datetime.datetime.now().strftime('%Y%m%dT%H%M%S')
backup = p.with_name('config.toml.pre-qwen-' + stamp + '-' + secrets.token_hex(3))
fd = os.open(backup, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
with os.fdopen(fd, 'w') as f:
    f.write(original)
os.chmod(p, 0o600)
p.write_text(s)
print('Configured local Qwen ASR; credential not displayed; backup:', backup)
PY
```

After applying, run the stdout-only checks:

```bash
voxtype -q transcribe tools/voice-asr/models/test_wavs/en.wav
voxtype -q transcribe tools/voice-asr/models/test_wavs/zh.wav
```

A running daemon must be restarted in the real graphical user session to load changes:

```bash
systemctl --user restart voxtype.service
systemctl --user is-active voxtype.service
```

Do not launch a second microphone daemon to work around an inaccessible user bus. The packaged service is `/usr/lib/systemd/user/voxtype.service`; local overrides may also exist and must be retained.

## Verification record

- On 2026-11-16, both official test WAVs already downloaded by this service passed through **Voxtype's own remote upload** to `127.0.0.1:8765`. The initial test used CLI overrides. After the parent applied the persistent configuration and moved ASR to its user systemd service, independent tests ran exactly `voxtype -q transcribe tools/voice-asr/models/test_wavs/en.wav` and the corresponding `zh.wav` command, **without any engine/endpoint/model/language/key CLI overrides** and with `VOXTYPE_WHISPER_API_KEY` removed from the child environment. Both exited 0, proving the default configuration authenticates successfully. No microphone recording or focus injection occurred.
- English (7.15 s): “The tribal chieftain called for the boy and presented him with fifty pieces of gold.”
- Chinese (5.59 s): “菜饭时间早上九点至下午五点。” This confirms protocol compatibility, **not** acceptable recognition quality; the sample transcription contains a likely opening-word error.
- The subagent's initial backup write was blocked by the workspace-only sandbox without changing live files. The parent subsequently completed the exact-command retry with proper authorization. Independent read-only assertions confirmed remote Whisper mode, local base URL, `qwen3-asr-1.7b`, auto language, no translation/prompt, 55-second cap, and mode-0600 configuration/backup. Hotkey and output settings match the backup exactly; all audio settings except the duration cap match. No old backup was overwritten. The user service restart is handled by the parent; the default-command tests above do not independently prove a running microphone daemon has reloaded.
- No `vox` alias was found in this repository's shell configurations or `.commonprofile`; use the installed `voxtype` command.

## Appendix: exact initially denied command

The parent session successfully used this literal command for its authorized **exact-command retry**. It contains no credential value. **Historical record only: do not rerun.**

```bash
python - <<'PY'
from pathlib import Path
import os,re,tomllib,json,datetime,secrets
p=Path('/home/flanzzc/.config/voxtype/config.toml')
s=p.read_text(); old=tomllib.loads(s)
env=Path('/home/flanzzc/dotconfig/tools/voice-asr/.env').read_text()
m=re.search(r'^ASR_API_KEY=(.+)$',env,re.M); assert m,'Missing ASR_API_KEY'
key=m.group(1).strip().strip('\"\'');assert len(key)>=32
s=s.replace('engine = "sensevoice"','engine = "whisper"',1)
s=s.replace('max_duration_secs = 60','max_duration_secs = 55',1)
a=s.index('[whisper]');b=s.index('\n[output]',a)
w=s[a:b].replace('language = "en"','language = "auto"',1).replace('mode = "local"','mode = "remote"',1)
w+='\nremote_endpoint = "http://127.0.0.1:8765"\nremote_model = "qwen3-asr-1.7b"\nremote_timeout_secs = 120\nremote_send_auto_language = false\ninitial_prompt = ""\nremote_api_key = '+json.dumps(key)+'\n'
s=s[:a]+w+s[b:];new=tomllib.loads(s)
assert new['hotkey']==old['hotkey'] and new['output']==old['output']
assert new['audio']==dict(old['audio'],max_duration_secs=55)
backup=p.with_name('config.toml.pre-qwen-'+datetime.datetime.now().strftime('%Y%m%dT%H%M%S')+'-'+secrets.token_hex(3))
fd=os.open(backup,os.O_WRONLY|os.O_CREAT|os.O_EXCL,0o600)
with os.fdopen(fd,'w') as f:f.write(p.read_text())
os.chmod(p,0o600)
p.write_text(s)
print('Updated local voxtype configuration; backup:',backup,'mode:0600; credentials not displayed')
PY
```
