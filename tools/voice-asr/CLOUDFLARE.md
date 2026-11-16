# Cloudflare Tunnel 部署：asr.zhengzhicheng.com

当前状态（2026-11-16）：**两个 HTTP API 路径例外已通过 Cloudflare API 配置并完成公网实测：无 Key / 错 Key 返回 origin 401，仅正确 ASR Key 即可查询模型并完成中、英文样本转写（200），不需要 Access cookie 或服务头。首页、静态资源、健康检查、WS 及相邻 API 路径仍跳转 Access 登录（302）。** 原全域 `asr` 应用及其策略前后逐项一致，其他域名未修改。实际应用属于 Zone 级（Account 级应用列表为空），此前认为现有 Token 只有 DNS 权限的判断已更正。Tunnel 未启用额外 Access JWT 校验，无需改 Tunnel 配置或重交 Token；origin 仍为 `http://127.0.0.1:8765`。Windows OpenTypeless 安装、录音和光标输入仍待本人实机确认。当前链路：

```text
Android / 电脑
  → HTTPS asr.zhengzhicheng.com
  → Cloudflare Access：网页/WS 要求身份；两个专用 HTTP API 路径 Bypass
  → 出站 Cloudflare Tunnel
  → http://127.0.0.1:8765
  → SenseVoice CPU（仍需独立 ASR API Key）
```

不需要 Tailscale、不开放路由器入站端口。Cloudflare 会终止 HTTPS，因此能接触音频和转写文本；不是端到端加密到本机的纯私有链路。不经过 Omi Cloud，也不用云转写模型。

## 1. 保留全域保护，只给两个 API 建路径例外

在自己的浏览器登录 [Cloudflare Dashboard](https://dash.cloudflare.com/)。以下为当前官方名称，控制台导航可能有所调整。DNS 已配置，不要重建 DNS、Tunnel 或连接器。

1. Zero Trust → Access controls → Applications，打开现有 `asr.zhengzhicheng.com` 的 Self-hosted 应用（例如 `Private ASR`）。**保留它，Path 留空，Allow → Include → Emails 仅本人实际登录邮箱。** 保留有效身份提供方或邮箱 OTP；不要在这个全域应用添加 Everyone / Bypass。
2. 返回 Applications → Add an application → Self-hosted，名称填 `ASR Transcriptions API`。Add public hostname：Subdomain `asr`，Domain `zhengzhicheng.com`，Path `/v1/audio/transcriptions`（若输入框自动显示 `/`，只填后面的内容）。不要填写通配符。这个应用只绑定下一步的新策略，不要修改会被其他应用复用的策略。
3. Add a policy：名称 `ASR key only`，Action **Bypass**；Include → Selector **Everyone**；保存 policy 和 application。不要用 Allow Everyone 替代 Bypass。
4. 同样新建第二个 Self-hosted 应用 `ASR Models API`，hostname 相同，Path `/v1/models`，只绑定 **Bypass → Include → Everyone**。也可在支持多 public hostname 的 UI 中合为一个应用，但必须仍是两条单独的路径条目。
5. 核对列表：一个无 path 的全域本人邮箱 Allow 应用，加上上述两个无通配符的路径应用。**不添加 `/v1/*`、`/v1/audio/*`、`/v1/audio/stream` 或全域 Bypass。** 首页、静态资源、`/healthz`、WS 继续匹配原全域应用。若已有 Service Auth 策略，可保留给 WS 脚本；HTTP BYOK 不再需要 Access Service Token。
6. 保存前检查下一节的 **Protect with Access**，保存后按验收表逐条测试。仍在 Access 403 时先检查匹配的应用，不要删除全域保护。

官方规则：**更具体 path 应用优先，且不继承父应用策略**；因此两个 API 例外不会要求本人邮箱。但 Access path 是层级匹配：这些无通配符条目不应被称作严格 HTTP exact-match ACL，未单独定义的子路径可能继承其策略。配置范围只选择上述两个完整 endpoint，不扩为前缀通配符；子路径不应承载额外功能，并需检查下文相邻路径测试。若要求连任意未知子路径都必须保持 Access，需另行设计严格路径过滤后再上线，不能宣称仅靠这里的 UI 已实现。

Bypass 只移除 Access 校验，不移除应用自己的 ASR Bearer Key；这些路径会成为公网可达的 Key 鉴权入口。Cloudflare 官方明确 Bypass 不执行 Access 安全控制、不记录 Access 请求日志。应使用高强度专用 ASR Key、保留后端大小/时长/并发限制及限流；Key 泄漏须轮换。不要把密钥发到聊天或提交 Git。

## 2. 复用已安装的 Tunnel 系统服务

**你已安装系统连接器，无需再运行 `./tunnelctl configure`、`check` 或 `run`，也不用再次提供 Tunnel Token。** 项目启动器仅保留作未使用系统服务时的备选。不要重复安装或启动第二个连接器。

1. Networking → Tunnels，打开安装命令所属的**同一个 Tunnel**。
2. 确认控制台连接器状态为 Healthy；本机 `active` 仅代表进程运行，不能代替 Cloudflare 侧连通确认。
3. 在该 Tunnel 的 Routes / Published application routes 核对现有路由（已存在则编辑核对，不要重复创建）：

   | 项目 | 值 |
   |---|---|
   | Subdomain | `asr` |
   | Domain | `zhengzhicheng.com` |
   | Path | 留空 |
   | Service type | `HTTP` |
   | URL | `127.0.0.1:8765` |

4. 保持默认 **HTTP Host Header**，不要改成 localhost；WS 同源校验需要保留公开域名。不要启用 Cache Everything 或给 API 添加缓存规则。不要配置不经 Access 的其他 hostname 路由到该 origin。
5. 打开路由的 Edit route → Additional application settings，检查 **Access / Protect with Access**（旧版 UI 位置可能不同）。官方说明：启用后，`cloudflared` 在转发 origin 前验证 `Cf-Access-Jwt-Assertion`；对应本地参数是 `originRequest.access.required: true`。**若它在全域路由启用，API 即使通过边缘 Bypass，也可能因没有 Access JWT 在连接器处被拒绝；不能把这个拒绝误判为 ASR Key 无效。**
6. 若已启用，先暂停上线并评估按上述两个完整 endpoint 精确分路：API 路由不要求 Access JWT，其余兜底网页/WS 路由继续要求 JWT，origin 均保持 localhost。Tunnel ingress 的路径匹配、优先顺序、归一化和兜底需单独审查与验收，不能直接照搬 Access path 语法；不要为了让 API 能用而盲目全局关闭 Protect with Access。本轮已通过 API 读取确认：当前 ASR ingress 和全局 originRequest 未启用此额外 JWT 校验，因此未修改 Tunnel 开关或路由，无需为当前部署新增精确分路。
7. 确认无此冲突后，用无痕浏览器测试网页 Access 登录，并分别验收无 Access cookie 的 HTTP API 和仍受保护的 WS。

当前 ASR 已运行，不要重复启动。2026-11-16 已切到 Qwen GPU 并配置用户 systemd 开机自启；重启 ASR 使用：

```bash
systemctl --user restart voice-asr-gpu.service
systemctl --user is-active voice-asr-gpu.service
```

**Tunnel 系统服务和 ASR 是不同进程。** ASR 由用户 `voice-asr-gpu.service` 管理，已验证 active/enabled、Linger=yes；Tunnel 仍由系统 `cloudflared.service` 管理。检查连接器用 `systemctl is-active cloudflared`，不要把可能带有 Token 的 connector service status、unit 内容或日志直接粘贴到聊天。详见 [GPU 与开机自启说明](GPU.md)。

若 Tunnel 已 Healthy 而访问失败，不要通过关闭 Access 或开放 8765 来解决。

## 3. Android 与电脑浏览器

1. 打开 <https://asr.zhengzhicheng.com>，应先看到 Cloudflare Access 登录，而不是转写页面。
2. 完成自己的身份验证，再进入转写网页。
3. 在服务器自己的终端执行 `./asrctl key`，把独立 API Key 填入页面；不要贴到聊天、网址或截图。
4. 使用网页麦克风（HTTPS 安全上下文，需允许权限），或上传最长 60 秒的录音。网页录音在 55 秒自动停止。

Access 登录 cookie 和 ASR API Key 是两层独立凭据；API Key 仅保存在当前页面内存。不要把长期 Access Service Token 放进浏览器网页。Android 浏览器麦克风和跨设备访问仍需你本人真机确认。

## 4. Windows OpenTypeless BYOK：仅 ASR Key

云侧例外与公网 HTTP 验收已完成。现在可在 OpenTypeless 的 BYOK 设置中选择 **Local / CustomWhisper**（按安装版本的实际标签选择），填写：

| 设置 | 值 |
|---|---|
| Base URL | `https://asr.zhengzhicheng.com/v1` |
| Model | `sensevoice-small` |
| API Key | 仅填 ASR token 本身，不带 `Bearer `，不是 Tunnel Token 或 Access Service Token |
| Language | 多语 / 自动（OpenTypeless 内部值 `multi`，省略请求的 `language` 字段）；不要强制 `zh` 或 `en` |
| Polish / AI 润色 | 关闭，避免文本再发往云端润色模型 |

服务端仅允许 `language=auto` 或空值；这是服务端约束，不要与 OpenTypeless UI 的 `multi` 值混淆。Key 由本人在服务器终端运行 `./asrctl key` 查看并安全填写，不要发送给助手。Base URL 不要重复加 `/audio/transcriptions`。这里是批量 HTTP 上传，不需要 WS，也不需要浏览器 Access 登录或 `CF-Access-*` 头。仅确认了目标配置，尚未在你的 Windows 安装版本实测；若它强制发送服务不支持的 language、prompt 等字段，应根据实际错误处理，不能声称完整兼容 Whisper。

## 5. WS 脚本客户端：仍需 Access Service Token + ASR Key

此节的 Access 凭据仅用于仍受保护的 WS；两个专用 HTTP API 配置生效后只需 ASR Key。客户端支持环境变量 `CF_ACCESS_CLIENT_ID`、`CF_ACCESS_CLIENT_SECRET`，两者必须同时设置；HTTP 和 WS 握手都会添加它们，不覆盖 ASR 凭据，且不跟随重定向泄漏凭据。不要把密钥字面量写进 shell history。可以在**自己的交互终端**隐藏读取：

```bash
cd /home/flanzzc/dotconfig/tools/voice-asr
read -r -p 'Access Client ID: ' CF_ACCESS_CLIENT_ID
read -r -s -p 'Access Client Secret: ' CF_ACCESS_CLIENT_SECRET; printf '\n'
export CF_ACCESS_CLIENT_ID CF_ACCESS_CLIENT_SECRET
# 本机客户端可从 .env 读取 ASR_API_KEY；其他设备还需安全设置这个独立环境变量。
.venv/bin/python client.py --url https://asr.zhengzhicheng.com recording.m4a
# 流式文件协议（16kHz、mono、PCM16LE；不是 Omi BLE 客户端）
.venv/bin/python client.py --url https://asr.zhengzhicheng.com --stream recording.wav
unset CF_ACCESS_CLIENT_ID CF_ACCESS_CLIENT_SECRET
```

以上 `read` 示例适用于 Bash。部署前可先执行 `.venv/bin/python client.py --help` 查看参数。WS 仍通过第一条 JSON start 消息携带 ASR token，不放在 URL 中；Access 凭据放在 HTTP upgrade 握手头。浏览器网页使用 Access cookie，不需要这两个服务头。

## 6. 验收与排错（公网 HTTP 已实测，Windows 与授权 WS 待实测）

2026-11-16 公网结果：两个 API 无 Key / 错 Key 均为 401；仅 Bearer Key 的模型查询为 200，中文 5.592 秒及英文 7.152 秒 WAV 均成功转写（200，模型处理约 0.125 / 0.134 秒；不是端到端延迟或准确率结论）。首页、`/healthz`、静态脚本、WS 握手入口和相邻 API 均为 Access 登录 302；两个 API 的 `/extra` 子路径在正确 Key 下为 404，无额外功能。带 Access 凭据的公网 WS 尚未验证，不能以未授权握手被拦截代替完整协议验收。

两个新增应用及策略（用于审计/回滚，不是密钥）：

- 转写应用 `56cc365b-cd6c-495b-b0cd-0c7cf4ebeecf`，策略 `fc9f7dfd-a194-4eb9-bcbf-78a4955e20f9`。
- 模型应用 `1fe879f1-eef8-4058-bb71-60b5b885299c`，策略 `68d472d4-9633-4a9c-8f12-af2d72aef0f8`。
- 保留原全域应用 `3980653e-286e-4289-9cad-733cf7363a68`，未改原策略或 Tunnel 路由。


测试 API 时不要携带 Access cookie 或 `CF-Access-*` 头；不要跟随重定向，以免把 Access 登录 HTML 当成成功响应。密钥只在本人终端使用，不贴请求头或截图。

| 检查 | 配置后的正确表现 |
|---|---|
| 无痕浏览器打开首页、静态资源和 `/healthz` | Access 登录 / 拒绝，不能直接访问 origin 内容 |
| `POST /v1/audio/transcriptions` 无 ASR Key / 错 Key | origin 返回 401，而不是 Access 登录 HTML；不执行转写 |
| `GET /v1/models` 无 ASR Key / 错 Key | origin 返回 401 |
| 仅正确 ASR Key 请求 `GET /v1/models` | JSON 列出 `sensevoice-small` |
| 仅正确 ASR Key 上传有效短音频 | JSON 含 text 和 segments；再用 OpenTypeless 测一次中英混说 |
| 无 Access 凭据握手 `/v1/audio/stream` | Access 拒绝或登录跳转，不能进入 Ready |
| WS 带两 CF 头和正确 start token | Ready → Results → Closed |
| `/v1/other`、`/v1/audio/other` | 仍受全域 Access 保护 |
| `/v1/models/extra`、`/v1/audio/transcriptions/extra` | 检查路径继承边界；不得提供额外功能，不能把可能的 origin 404 称为 Access 保护成功 |
| 其他机器直接访问服务器 LAN/Tailscale 的 8765 | 不应存在监听；无需关闭整个 Tailscale 服务 |

若任一网页/WS 意外绕过 Access，删除或停用**新建的两个例外应用**以恢复全域保护，保留原全域应用，再排查；不要先把原应用删除。

### 浏览器显示带 App AUD 的 Access 403

这表明请求已到 Access 拒绝页，不能据此确认 Tunnel 到 origin 的路由可用。`WARP: off`、`Gateway: off`、`MTLS Status: NONE` 是连接属性，不单独构成错误；只有策略要求这些条件时才影响准入。

1. 在 Applications 中找到保护 `asr.zhengzhicheng.com` 的应用。核对其 AUD 与错误页一致，避免编辑了另一个或重叠域名应用。
2. 核对应用已绑定 **Allow** 策略，Include → **Emails** 精确填写实际登录邮箱。仅有 Service Auth 不能代替浏览器身份策略；不要把服务 Token 添加成浏览器 Allow 的 Require 条件。
3. 核对 Require / Exclude 和前置 Block 策略。如存在 WARP、Gateway、证书或设备姿态要求，先确认它们是否符合“本人邮箱登录、无需 VPN”的部署目标；不要无差别取消有意设置的安全要求。
4. 用无痕窗口重试。区分“未显示登录页就 403”和“邮箱/验证码验证后 403”，并在 Access authentication logs 中查对应时间、身份和应用的拒绝记录。若没有对应日志，不能仅凭日志缺失排除 Access；继续核对实际匹配应用与登录方法。
5. 如果网页仍失败，提供原全域应用 Policies（Action、Include、Require、Exclude）及登录方法截图。遮住邮箱和任何密钥。不要关闭全域 Access、给网页添加 Everyone / Bypass 或改成公开监听来排错；已授权的两个 API 路径例外按第 1 节单独配置。

Cloudflare 控制台登录不等于已经通过该应用的 Access 身份验证。浏览器 Allow 与脚本 Service Auth 是两条独立准入路径；通过任一路径后，转写仍要求 ASR API Key。

### 其他错误

- 502：检查 localhost ASR 是否运行、origin 地址和端口是否正确。
- Tunnel Down/1033：检查连接器进程、token、出站网络；Tunnel 使用出站 7844（QUIC/HTTP2），不要为此开放入站端口。
- HTTP BYOK 返回重定向/Access 403：检查两个路径应用、实际匹配应用及 Protect with Access JWT 校验；不要添加全域 Bypass。WS 脚本仍需检查 **Service Auth** policy、token 到期与两个请求头。
- API 429：可能是 CPU 单推理锁忙或应用限流；限流响应含 `Retry-After`，不是 Access 凭据错误。已新增单进程、共享 Key 全局滑动 60 秒限额：转写 POST 默认 30 次/分钟，models GET 默认 120 次/分钟，**网页和专用 API 共用额度**。先鉴权再计数；已鉴权的无效请求及 busy 请求也计数，限流时不读取上传 body。可用 `ASR_TRANSCRIPTIONS_PER_MINUTE`（1..600）、`ASR_MODELS_PER_MINUTE`（1..6000）调整；重启清零，不信任 XFF/CFIP，不等于边缘 DDoS 防护。仍保留 16 MiB multipart、60 秒音频、30 秒上传及单推理锁。
- WS 1008：核对公开 Host 未被覆写、JSON start token 和 PCM 格式。Cloudflare 维护时也可能断开长连接，客户端应设计重连；当前命令行客户端不自动无限重试。
- 不开启 cloudflared debug 日志：该级别可能记录含密钥的请求头。
- Tunnel Token 泄漏：在 Cloudflare 轮换/撤销 connector token；Access Service Token 泄漏：单独轮换对应 service secret。不要把不同 token 混用。

## 官方资料

- [Dashboard 创建 Tunnel](https://developers.cloudflare.com/cloudflare-one/networks/connectors/cloudflare-tunnel/get-started/create-remote-tunnel/)
- [Access Self-hosted 应用](https://developers.cloudflare.com/cloudflare-one/access-controls/applications/http-apps/self-hosted-public-app/)
- [Access Application paths：更具体路径优先与继承边界](https://developers.cloudflare.com/cloudflare-one/access-controls/policies/app-paths/)
- [Access Policies：Bypass → Include Everyone 及安全/日志限制](https://developers.cloudflare.com/cloudflare-one/access-controls/policies/#bypass)
- [Tunnel Protect with Access：连接器转发前的 JWT 校验](https://developers.cloudflare.com/cloudflare-one/networks/connectors/cloudflare-tunnel/configure-tunnels/origin-parameters/#access)
- [Access Service Tokens：WS 双请求头与 Service Auth](https://developers.cloudflare.com/cloudflare-one/access-controls/service-credentials/service-tokens/)
- [固定版本 cloudflared 2026.11.0](https://github.com/cloudflare/cloudflared/releases/tag/2026.11.0)
