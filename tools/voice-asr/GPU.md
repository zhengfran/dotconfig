# Qwen3-ASR GPU 主力与 SenseVoice CPU 备用

## 当前状态（2026-11-16）

已在 RTX 5060 Ti 16GB 上启动 **Qwen3-ASR-1.7B / CUDA / BF16**，替换原来的 CPU 进程，仍只监听 `127.0.0.1:8765`。Cloudflare Tunnel、Access 策略、域名和 API Key 均未改变。ASR 已由用户 systemd 单元 [`voice-asr-gpu.service`](voice-asr-gpu.service) 管理，状态 **active / enabled**，用户 **Linger=yes**，因此开机可启动、不依赖本次聊天或桌面登录。已停止原会话后台进程。系统 `cloudflared.service` 保持独立管理 Tunnel，不负责启动 ASR。未为了验收而重启整台机器。

- GPU 识别使用官方 `qwen-asr` + Transformers/PyTorch，**不是 sherpa-onnx 的 Qwen 导出模型**。
- 分段仍使用 sherpa-onnx 的 Silero VAD；CPU 备用仍是原有 SenseVoice Small INT8。
- 自动识别中英文，不强制中文、不翻译、不做 LLM 润色；不存在失败后偷偷回退 CPU 的行为。
- 保留单请求推理锁、原有 Key 校验、限流、上传大小/时间和音频时长限制。

## 客户端无需重新配置

OpenTypeless 原配置可继续用：

| 项目 | 值 |
| --- | --- |
| Base URL | `https://asr.zhengzhicheng.com/v1` |
| Model | 推荐 `qwen3-asr-1.7b`；原 `sensevoice-small` 也可用 |
| API Key | 原 Key 的裸字符串，不自行加 `Bearer ` |
| Language | `multi`，不固定中文或英文 |
| Polish | 关闭，先评价原始转写 |

`sensevoice-small` 目前是兼容别名，**会调用 GPU Qwen，而不是 CPU SenseVoice**。响应里的 `model` 为 `qwen3-asr-1.7b`。`GET /v1/models`（带原 Bearer Key）也会返回 `active_model` 和 `aliases`，避免误判实际模型。

网页仍是 <https://asr.zhengzhicheng.com/>：Access 登录后，填原 Key 即可，上传结果会显示实际模型。无需 Tailscale。

## 开机自启、服务管理与 CPU 回退

用户单元链接位于 `~/.config/systemd/user/voice-asr-gpu.service`，指向本项目的服务定义；勿移动项目目录。服务直接运行已安装虚拟环境，不在每次启动时下载依赖或权重；仅使用本地模型，故障后每 15 秒重试，GPU 暂未就绪时不会静默换成 CPU。用户已经启用 Linger，注销后服务也保持运行。

以下命令在**宿主终端**执行。不要同时另开同端口的前台 ASR，也不要使用宽泛的 `pkill python`。

```bash
systemctl --user is-enabled voice-asr-gpu.service
systemctl --user is-active voice-asr-gpu.service
systemctl --user restart voice-asr-gpu.service
journalctl --user -u voice-asr-gpu.service -n 40 --no-pager

# 临时回退：先停止 GPU 单元，再在本项目目录启动 CPU
systemctl --user stop voice-asr-gpu.service
./asrctl serve --host 127.0.0.1 --port 8765

# 恢复 GPU：先 Ctrl+C 停止上面的 CPU 前台进程，再执行
systemctl --user start voice-asr-gpu.service
```

本机 Voxtype 已配置为直连 `http://127.0.0.1:8765` 的 Qwen；保留原热键和上屏方式，自动中英识别。CLI 默认配置调用中、英文样本均已验证。详见 [Voxtype 配置说明](VOXTYPE.md)。

两者共用同一 Key、端口和域名，不需要重建 Tunnel 或修改 DNS。手动回退 CPU 时，客户端模型选择 `sensevoice-small`；如果曾明确选为 `qwen3-asr-1.7b`，应改回旧名称。当前没有自动故障切换。

重新准备环境才需要：

```bash
UV_CACHE_DIR="$PWD/.cache" UV_PYTHON_INSTALL_DIR="$PWD/.python" \
  uv sync --extra gpu --default-index https://pypi.org/simple
./asrctl setup-gpu
```

权重固定到官方仓库 `Qwen/Qwen3-ASR-1.7B` revision `7278e1e70fe206f11671096ffdd38061171dd6e5`，下载后核验哈希，推理仅从本地加载。依赖锁定 `qwen-asr==0.0.6`、`torch==2.10.0`（本机 CUDA 12.8 build）、`transformers==4.57.6`。模型、环境和密钥均不进 Git。

## 已验证与未验证

- 124 项 Python 测试通过，包括 Qwen 参数/设备检查、拒绝静默 CPU 回退、默认后端选择、旧模型别名、认证和限流回归；3 项前端测试通过。
- 真实公网 Bearer-only HTTP：中、英文 WAV 与拼接中英音频均成功，实际返回 Qwen 模型名；JSON 和 text 响应均成功。
- 本机真实 PCM WebSocket 成功；**公网 WS 仍保留 Access**，本次没有新的 Access 凭据来做公网已登录 WS 验收。
- 公网缺/错 Key 返回 401；首页、健康检查、静态文件和 WS 路径仍跳转 Access 登录。
- 英文样本 7.152 秒、预热后服务处理约 0.3603 秒；中英拼接样本 12.744 秒、处理约 0.552 秒。含网络往返分别约 0.415 / 0.597 秒。首次推理约 16 秒，包含初始化/预热开销；这些不是你的自然混说准确率基准，也不是延迟保证。
- 拼接测试只是接口与模型联通验证，不代表自然 code-switch 场景。没有你的原始音频，尚未做同录音 CPU/GPU 准确率对照。请重读之前那句中英文混说，先比较英文保留、中文词替换和是否插入无关内容。
- VAD 分段上限仍约 15 秒；停顿切段后返回结果，不是原生逐字缓存流式。上传不超过 60 秒，网页录音上限 55 秒；不提供说话人分离或精确词对齐。

模型可能仍识别错，不要将转写正确性等同于服务连通性。当前旧依赖仍有一个已知 Starlette/httpx 弃用警告，不影响测试通过；Qwen 启动时也会提示默认 `temperature` 配置被忽略。

实现见 [Qwen 引擎](qwen_engine.py)、[权重下载校验](download_qwen.py)、[服务接口](voice_asr.py) 和 [启动入口](manage.py)。
