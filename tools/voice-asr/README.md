# 私有语音转写服务（GPU 主力 / CPU 备用）

当前主力：**Qwen3-ASR-1.7B + 官方 qwen-asr/Transformers + CUDA BF16（RTX 5060 Ti 16GB）**。CPU 备用仍为 SenseVoice Small INT8 + sherpa-onnx；两者共用 sherpa-onnx 的 Silero VAD。中英文自动识别，不使用 Omi Cloud 或第三方转写 API。

2026-11-16 已切换 GPU 并完成公网真实音频验证。**域名、Key 和客户端配置保持不变**：旧 `sensevoice-small` 现在是当前默认模型的兼容别名，响应的 `model` 会明确返回 `qwen3-asr-1.7b`；不是仍在跑 SenseVoice。也可主动将客户端模型改为 `qwen3-asr-1.7b`。启动、CPU 回退和测试边界见 [GPU 部署说明](GPU.md)。ASR 已启用用户 systemd 开机自启（`voice-asr-gpu.service` active/enabled，Linger=yes）；系统 Tunnel 服务保持不变。本机 Voxtype 已改为直连 Qwen，保留热键与上屏方式，详见 [Voxtype 配置说明](VOXTYPE.md)。

## 现在如何远程连接

**当前通过 Cloudflare Tunnel 发布：专用 HTTP API 仅需 ASR Key，网页/WS 保留 Access，云侧配置和公网 API 验收已完成。** 入口是 <https://asr.zhengzhicheng.com>，本机只监听 `127.0.0.1:8765`；无需重新提供 Tunnel Token。实测无 Key / 错 Key 为 401，仅 Bearer Key 查询模型及中、英文音频转写均为 200，首页/健康检查/静态资源/WS 仍跳转 Access 登录。原全域策略及其他域名未修改；Windows OpenTypeless 的实际录音与光标输入尚待本人确认。详见 [Cloudflare 部署说明](CLOUDFLARE.md)，手机不需要 Tailscale。

- 保留原全域 Self-hosted 应用的 **Allow → 本人邮箱**，继续保护网页、静态资源、`/healthz` 和 `/v1/audio/stream`。
- 只为完整路径 `/v1/audio/transcriptions` 和 `/v1/models` 分别建立路径应用，使用 **Bypass → Include Everyone**，由后端 ASR Bearer Key 鉴权。不开放 `/v1/*`、WS 或全域 Bypass。Access 路径有子路径继承语义，不是严格 exact-match ACL，边界与验收见部署说明。
- 若 Tunnel 的 **Protect with Access** 已启用，Bypass 请求仍可能因缺 Access JWT 被连接器拒绝；先评估精确路径分路，不能盲目全局关闭它。

### Windows OpenTypeless

云侧配置和公网 HTTP 验收已完成；BYOK 选择 **Local / CustomWhisper**：Base URL `https://asr.zhengzhicheng.com/v1`，Model `sensevoice-small`，API Key 只填 ASR token（不带 `Bearer `），Language 选择多语/自动（OpenTypeless 内部值 `multi`，会省略请求的 `language` 字段），不要强制 `zh` / `en`；服务端仅允许 `auto` / 空值，这是服务端约束，不是客户端 UI 值。**关闭 Polish / AI 润色**。Key 由本人在服务器终端执行 `./asrctl key` 查看，不发送到聊天。这里只使用批量 HTTP；WS 仍需 Access + ASR Key。不同版本的实际 UI 和请求字段待 Windows 实测，不承诺完整 Whisper 兼容。

## 旧 Tailscale 连接示例（已停止，不是当前入口）

以下内容仅保留作历史用法参考。之前的 `100.65.33.59:8765` 监听已由 localhost 入口取代。本段描述历史阶段；当前 ASR 已由用户 `voice-asr-gpu.service` 开机自启，Tunnel 由系统 `cloudflared.service` 管理。

### Android：先上传一段系统录音

1. 在手机安装并登录 Tailscale，加入服务器所在 tailnet。
2. 用手机浏览器打开 <http://100.65.33.59:8765>。
3. 在服务器终端执行以下命令获取 API Key；不要把它贴到公开聊天、截图或网址中。

   ```bash
   /home/flanzzc/dotconfig/tools/voice-asr/asrctl key
   ```

4. 在页面粘贴 API Key。
5. 上传最长 60 秒的录音。也可尝试页面的“手机系统录音”文件选择按钮；是否调起录音应用由浏览器决定。
6. 点击“上传并转写”，复制结果。

**HTTP 页面不能直接使用浏览器麦克风。** Tailscale 已加密设备间链路，但浏览器仍要求 HTTPS 或 localhost 安全上下文。不要关闭浏览器安全检查。在当时的旧 Tailscale 阶段，可靠路径是系统录音后上传，尚未配置 HTTPS；这不描述当前 Cloudflare HTTPS 域名的状态。网页麦克风在 HTTPS 或 localhost 下支持，55 秒自动停止，为编码与调度留余量。

手机 API Key 只在页面内存中保存，不写 localStorage；重新载入页面需重新填写。建议使用个人设备，避免浏览器扩展接触录音和密钥。

### 其他电脑：网页或 HTTP API

加入同一 tailnet 后，可打开同一网页。命令行示例：

```bash
# 手动粘贴密钥到隐藏输入；不要把真实密钥写进命令历史。
read -r -s -p 'ASR API key: ' ASR_API_KEY; printf '\n'
export ASR_API_KEY
curl --noproxy '*' --fail-with-body \
  -H "Authorization: Bearer ${ASR_API_KEY}" \
  -F model=sensevoice-small \
  -F 'file=@/path/to/recording.m4a' \
  http://100.65.33.59:8765/v1/audio/transcriptions
unset ASR_API_KEY
```

响应示例（内容仅示意，不是实测准确率）：

```json
{
  "text": "今天讨论 deployment pipeline。",
  "model": "sensevoice-small",
  "duration": 4.2,
  "processing_seconds": 0.15,
  "segments": [{"text": "今天讨论 deployment pipeline。", "start": 0.0, "end": 4.1}]
}
```

可选 `response_format=text` 返回纯文字。`prompt`（≤1000 字）是词汇提示，作为 Qwen 的 context 传入。`response_format=verbose_json` 会在说话人切换处切开片段，并给每个片段加上 `embedding`：512 维单位向量声纹（3D-Speaker ERes2Net），短于 1 秒的片段为 `null`。两段声纹的点积越接近 1，越可能是同一个人。说话人模型由 `./asrctl setup` 下载，CPU 运行。此接口是 OpenAI 风格的子集，不承诺完整兼容：不支持翻译、SRT 或强制语言。`language` 仅允许 `auto` 或空值。

### 电脑网页需要直接录音时

如服务器本来已配置可用 SSH，可用本地转发；本轮没有启用 SSH 或更改 SSH 配置：

```bash
ssh -N -L 18765:100.65.33.59:8765 flanzzc@100.65.33.59
```

然后在客户端浏览器打开 <http://localhost:18765>，填入相同 API Key。localhost 满足浏览器安全上下文要求。浏览器和操作系统仍须授予麦克风权限。

## PCM WebSocket：供未来 Omi/采集客户端接入

当前目标地址：`wss://asr.zhengzhicheng.com/v1/audio/stream`；仍受 Access 保护，浏览器先登录，脚本需 Access Service Token 握手头，随后再用 ASR Key。两条 HTTP API 的 Bypass 不包括 WS。不要把 API Key 放到 URL。

1. 建立 WebSocket 后，10 秒内发送首个文本帧：

   ```json
   {"type":"start","token":"YOUR_API_KEY"}
   ```

2. 等待 `Ready`：

   ```json
   {"type":"Ready","sample_rate":16000,"format":"pcm_s16le","channels":1,"max_chunk_bytes":65536}
   ```

3. 发送二进制 PCM：16 kHz、单声道、signed 16-bit little-endian；**无 WAV 头，不是 Opus**。推荐每帧 100 ms（3200 bytes），每帧不超过 65536 bytes，字节数须为偶数。客户端须同时接收结果并遵守 WebSocket 背压。
4. 检测到完整语音段后，服务返回：

   ```json
   {"type":"Results","segments":[{"text":"你好 hello。","start":0.1,"end":2.3}],"is_final":true}
   ```

5. 结束时发送 `{"type":"CloseStream"}`；服务器刷新尾段，然后返回 `Closed` 并以 1000 关闭。

这是 **VAD 分段后的非流式识别**，不是逐字实时 partial。停顿阈值 0.5 秒；持续说话约 15 秒强制分段。时间为当前连接中的段落时间，不是词级强制对齐。重复传输音频不会自动去重。重连后时间从零开始。最多 4 个 WS 连接，90 秒无消息关闭。

**本轮未实现 Android Omi BLE 桥接应用，也未连接 CV1 真机。** 目前手机系统录音上传可独立使用。要把 CV1 HW5.0 音频送入这个接口，还需手机端 BLE 采集、按实际 codec 解码 Opus、重连和后台保活。不要用 Omi 官方 App 的 Custom STT 冒充完全脱云：官方 App 仍可能把文本发送到其后端。

## 安装、启动和测试

当前 GPU 服务已开机自启，管理用 `systemctl --user restart voice-asr-gpu.service`，不要额外启动第二个实例；GPU 安装和 CPU 回退见 [GPU 说明](GPU.md)。下方保留 CPU 备用安装步骤，运行前应先停止 GPU 用户单元。

依赖：Linux、`uv`、Python 3.12、`ffmpeg`。本机已经准备完成。没有改动全局 Python 环境。

```bash
cd /home/flanzzc/dotconfig/tools/voice-asr
# 首次在另一台机器安装：
UV_CACHE_DIR="$PWD/.cache" UV_PYTHON_INSTALL_DIR="$PWD/.python" \
  uv sync --python 3.12 --default-index https://pypi.org/simple
./asrctl setup

# 安全默认仅本机，当前 Tunnel origin：
./asrctl serve --host 127.0.0.1 --port 8765
```

只运行一个服务实例。GPU 用户单元已配置故障后自动重启；手动跑 CPU 前先 `systemctl --user stop voice-asr-gpu.service`，否则会端口冲突。CPU 前台进程用 Ctrl+C 停止，再用 `systemctl --user start voice-asr-gpu.service` 恢复 GPU。

首次 setup 下载约 240 MB 模型和样本，逐个验证固定哈希，保留模型许可。重跑不覆盖现有密钥。`.env` 权限应为 0600；可配置 `ASR_THREADS`（默认 4）、`ASR_HOST`、`ASR_PORT`、`ASR_MODEL_DIR`。不应把真实 `.env` 加入 Git，也不要公开服务到互联网。

随附文件客户端：

```bash
cd /home/flanzzc/dotconfig/tools/voice-asr
export UV_CACHE_DIR="$PWD/.cache" UV_PYTHON_INSTALL_DIR="$PWD/.python"
uv run --frozen python client.py models/test_wavs/zh.wav --url http://127.0.0.1:8765
uv run --frozen python client.py models/test_wavs/en.wav --url http://127.0.0.1:8765 --stream
uv run --frozen pytest -q
uv run --frozen ruff check voice_asr.py manage.py client.py tests
bash -n asrctl
node --check web/app.js
```

`client.py` 从环境变量或本机私有 `.env` 取密钥。远程电脑须自行设置 `ASR_API_KEY`，不需要把服务器 `.env` 复制过去。`--stream` 将文件转成 PCM 测试 WS 协议，不是真实麦克风采集。

## 限制、隐私与验证记录

- HTTP multipart 总体上限 16 MiB，页面/文件客户端上限 15 MiB；解码后最多 60 秒。长录音应先切段。
- CPU 单次执行一个计算任务；HTTP 忙时返回 429。不要并行批量上传。短任务与 WS 共享同一识别器。
- 新增单进程、共享 Key 全局滑动 60 秒限流：转写 POST 默认 30 次/分钟，models GET 默认 120 次/分钟，**网页与专用 HTTP API 共用额度**。先鉴权再计数，已鉴权的无效及 busy 请求也计数；限流时不读上传 body，429 含 `Retry-After`。`ASR_TRANSCRIPTIONS_PER_MINUTE` 可设 1..600，`ASR_MODELS_PER_MINUTE` 可设 1..6000。重启清零，不信任 XFF/CFIP，不是边缘 DDoS 防护。
- 上传/音频解码各有 30 秒超时。无鉴权的最小健康检查是 `GET /healthz`。
- 无 CORS 放行；网页与 API 同源。API Key 必须经 `Authorization: Bearer ...` 发送。
- 推理不调用外部 API，不主动保留用户音频或文字，不写访问日志。multipart 解析可能临时落盘并在请求结束时清理；这不等于安全擦除，也不保证系统 swap、代理或浏览器不留痕。
- 程序只承诺“已返回的 VAD 完整段是最终文本”；录音背景噪声、专有名词和短词可能识别错误。SenseVoice CPU 是备用模型，不是原先 GPU 主模型的质量替代。
- 软件依赖许可与模型许可分别计算。下载目录包含上游模型 LICENSE；不要把全部权重称为 MIT/Apache-2.0。

2026-11-16 本机验证：37 项 pytest 通过（含 4 项真实 CPU 模型/VAD 测试）；ruff、bash、Node 语法检查通过。测试依赖有 1 条 Starlette/httpx 弃用警告，未影响本轮测试。

实际 TCP/HTTP 测试通过：无密钥 401、有密钥中文/英文 WAV 转写、M4A/WebM/MP3 转写、WS PCM 输入与 CloseStream 尾段刷新、文件客户端。约 5.6 秒中文样本单次服务处理约 0.11 秒，约 7.2 秒英文样本约 0.13 秒（4 CPU threads，模型预热后，短样本，不是普遍性能承诺）。识别结果存在错字，未测个人自然中英混说准确率。

仅从服务器自身经 Tailscale 地址验证。**Android 浏览器、实际麦克风、跨设备网络/ACL、CV1 BLE 尚未真机验证**；不能把本机可访问当作手机已连通。

## 排错

| 现象 | 检查 |
|---|---|
| 页面打不开或 Access 403 | 按 Cloudflare 部署说明核对匹配应用、本人邮箱 Allow、Tunnel Healthy 和 localhost ASR；不要公开 8765 |
| 401 | 重新在服务器运行 `./asrctl key`，填入当前密钥；刷新页面后需要重填 |
| 429 | 等当前识别/上传完成后重试 |
| 413 | 文件太大或解码后超过 60 秒；切短后重试 |
| 400 | 不支持的媒体、空录音、重复/不支持的表单字段；先用 WAV 验证 |
| 网页麦克风不可用 | 使用 HTTPS 域名，完成 Access 登录，检查浏览器/操作系统麦克风权限；尚未真机验收 |
| 重启后不能访问 | ASR 没有自启动；重新启动 `./asrctl serve --host 127.0.0.1 --port 8765`；cloudflared 自启不等于 ASR 自启 |

后续 GPU 上线后，可在相同 HTTP/PCM 入口后加入 Qwen3-ASR-1.7B 后端；本轮只安装并验证 CPU 备用方案。
