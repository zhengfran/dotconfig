'use strict';

(() => {
  // Leave headroom beneath the server's strict 60-second decoded-audio limit.
  const RECORD_LIMIT_SECONDS = 55;
  const byId = (id) => document.getElementById(id);
  const ui = Object.fromEntries([
    'api-key', 'clear-key', 'transport-note', 'audio-file', 'capture-file',
    'file-name', 'upload', 'record', 'stop', 'cancel', 'microphone-note',
    'record-time', 'record-progress', 'record-limit', 'record-note', 'status', 'result', 'result-meta',
    'copy', 'copy-note', 'segments', 'segments-details'
  ].map((id) => [id, byId(id)]));
  const canRecord = window.isSecureContext && Boolean(navigator.mediaDevices?.getUserMedia) && typeof MediaRecorder !== 'undefined';
  let phase = 'idle';
  let selectedFile = null;
  let capture = null;
  let uploadController = null;

  function status(message, kind = 'info') {
    ui.status.textContent = message;
    ui.status.dataset.kind = kind;
  }

  function render() {
    const busy = phase !== 'idle';
    ui['api-key'].disabled = busy;
    ui['clear-key'].disabled = busy;
    ui['audio-file'].disabled = busy;
    ui['capture-file'].disabled = busy;
    ui.upload.disabled = busy || !selectedFile;
    ui.record.disabled = busy || !canRecord;
    ui.record.hidden = phase === 'recording';
    ui.stop.hidden = phase !== 'recording';
    ui.cancel.hidden = !busy;
    ui.cancel.textContent = phase === 'uploading' ? '取消请求' : '取消录音';
  }

  function hasKey() {
    if (ui['api-key'].value.trim()) return true;
    status('请先输入 API Key，再开始转写或录音。', 'error');
    ui['api-key'].focus();
    return false;
  }

  function formatTime(seconds) {
    if (typeof seconds !== 'number' || !Number.isFinite(seconds) || seconds < 0) return '—';
    const minutes = Math.floor(seconds / 60);
    return `${String(minutes).padStart(2, '0')}:${(seconds % 60).toFixed(1).padStart(4, '0')}`;
  }

  function showResult(data) {
    ui.result.value = data.text;
    ui.copy.disabled = !data.text;
    ui['copy-note'].textContent = '也可直接选中文字，使用系统菜单复制。';
    const duration = typeof data.duration === 'number' && Number.isFinite(data.duration) ? `${data.duration.toFixed(1)} 秒音频` : '时长未知';
    const elapsed = typeof data.processing_seconds === 'number' && Number.isFinite(data.processing_seconds) ? ` · 处理 ${data.processing_seconds.toFixed(2)} 秒` : '';
    ui['result-meta'].textContent = `${duration}${elapsed} · ${typeof data.model === 'string' ? data.model : 'sensevoice-small'}`;
    ui.segments.replaceChildren();
    const segments = Array.isArray(data.segments) ? data.segments : [];
    for (const segment of segments) {
      if (!segment || typeof segment.text !== 'string') continue;
      const item = document.createElement('li');
      const time = document.createElement('span');
      time.className = 'segment-time';
      time.textContent = `${formatTime(segment.start)} – ${formatTime(segment.end)}`;
      const text = document.createElement('span');
      text.textContent = segment.text;
      item.append(time, text);
      ui.segments.append(item);
    }
    ui['segments-details'].hidden = !ui.segments.children.length;
  }

  async function transcribe(file) {
    if (phase !== 'idle' || !file || !hasKey()) return;
    if (!file.size) {
      status('音频文件为空，请重新选择或录音。', 'error');
      return;
    }
    const controller = new AbortController();
    uploadController = controller;
    phase = 'uploading';
    render();
    status('正在上传并识别，请稍候…（取消仅中断本页请求）');
    const form = new FormData();
    form.append('file', file, file.name || 'recording.webm');
    form.append('model', 'sensevoice-small');
    form.append('response_format', 'json');
    let timedOut = false;
    const timeout = setTimeout(() => { timedOut = true; controller.abort(); }, 180000);
    try {
      const response = await fetch('/v1/audio/transcriptions', {
        method: 'POST',
        headers: { Authorization: `Bearer ${ui['api-key'].value.trim()}` },
        body: form,
        signal: controller.signal,
        // Access authenticates same-origin uploads with its HttpOnly session cookie.
        credentials: 'same-origin',
        redirect: 'error',
        cache: 'no-store'
      });
      if (!response.ok) {
        const messages = {
          400: '音频无法处理，请检查格式、时长或文件内容。',
          401: 'API Key 无效或未授权，请检查后重试。',
          403: '服务器拒绝访问，请检查 API Key 和访问权限。',
          413: '音频文件太大，请缩短音频后重试。',
          415: '服务器不支持此音频格式，请换用 WAV、MP3 或 M4A。',
          422: '音频或参数不符合要求，请确认音频不超过 60 秒。',
          429: '服务器繁忙或请求过多，请稍后重试。',
          503: '转写服务尚未就绪，请稍后重试。'
        };
        status(messages[response.status] || `服务器返回错误（HTTP ${response.status}），请稍后重试。`, 'error');
        return;
      }
      const data = await response.json();
      if (!data || typeof data.text !== 'string') throw new Error('invalid-response');
      if (controller.signal.aborted) return;
      showResult(data);
      status(data.text.trim() ? '转写完成。' : '识别完成，未检测到可转写的语音。');
    } catch (error) {
      if (controller.signal.aborted) {
        status(timedOut ? '请求已超时（3 分钟），请稍后重试。服务器可能仍在处理。' : '请求已取消，服务器可能仍在处理；本页不再接收结果。', timedOut ? 'error' : 'info');
      } else {
        status('转写失败：网络不可达、连接中断或服务返回了无效数据，请重试。', 'error');
      }
    } finally {
      clearTimeout(timeout);
      if (uploadController === controller) {
        uploadController = null;
        phase = 'idle';
        render();
      }
    }
  }

  function cleanupCapture(session) {
    clearInterval(session.ticker);
    clearTimeout(session.limit);
    if (session.stream) session.stream.getTracks().forEach((track) => track.stop());
  }

  function cancelCapture(message) {
    const session = capture;
    if (!session) return;
    session.cancelled = true;
    capture = null;
    if (session.recorder && session.recorder.state !== 'inactive') session.recorder.stop();
    cleanupCapture(session);
    phase = 'idle';
    render();
    status(message);
  }

  function stopRecording() {
    const session = capture;
    if (phase !== 'recording' || !session || session.stopping) return;
    session.stopping = true;
    clearInterval(session.ticker);
    clearTimeout(session.limit);
    phase = 'stopping';
    render();
    status('录音已停止，正在准备上传…');
    if (session.recorder.state !== 'inactive') session.recorder.stop();
  }

  async function startRecording() {
    if (phase !== 'idle' || !canRecord || !hasKey()) return;
    const session = { cancelled: false, chunks: [], stream: null, recorder: null, ticker: null, limit: null, stopping: false };
    capture = session;
    phase = 'requesting';
    ui['record-time'].textContent = '00:00';
    ui['record-progress'].value = 0;
    render();
    status('请允许浏览器使用麦克风。取消后可忽略尚未关闭的权限弹窗。');
    try {
      const stream = await navigator.mediaDevices.getUserMedia({ audio: true });
      session.stream = stream;
      if (capture !== session || session.cancelled) {
        cleanupCapture(session);
        return;
      }
      if (document.hidden) {
        cancelCapture('页面处于后台，已取消录音并释放麦克风。请回到前台重新录音。');
        return;
      }
      const mimeTypes = ['audio/webm;codecs=opus', 'audio/mp4', 'audio/ogg;codecs=opus', 'audio/webm'];
      const mimeType = mimeTypes.find((type) => MediaRecorder.isTypeSupported(type));
      const recorder = mimeType ? new MediaRecorder(stream, { mimeType }) : new MediaRecorder(stream);
      session.recorder = recorder;
      recorder.addEventListener('dataavailable', (event) => {
        if (!session.cancelled && event.data.size) session.chunks.push(event.data);
      });
      recorder.addEventListener('error', () => {
        if (capture === session) cancelCapture('录音出错，已取消。请检查麦克风或使用系统录音上传。');
      });
      recorder.addEventListener('stop', () => {
        cleanupCapture(session);
        if (capture !== session || session.cancelled) return;
        capture = null;
        phase = 'idle';
        render();
        const type = recorder.mimeType || session.chunks[0]?.type || 'audio/webm';
        const extension = type.includes('mp4') ? 'm4a' : type.includes('ogg') ? 'ogg' : 'webm';
        const file = new File(session.chunks, `recording.${extension}`, { type });
        session.chunks = [];
        void transcribe(file);
      });
      stream.getAudioTracks().forEach((track) => track.addEventListener('ended', () => {
        if (capture === session && phase === 'recording') stopRecording();
      }));
      recorder.start(250);
      session.startedAt = performance.now();
      phase = 'recording';
      const tick = () => {
        const seconds = Math.min(RECORD_LIMIT_SECONDS, Math.floor((performance.now() - session.startedAt) / 1000));
        ui['record-time'].textContent = `${String(Math.floor(seconds / 60)).padStart(2, '0')}:${String(seconds % 60).padStart(2, '0')}`;
        ui['record-progress'].value = seconds;
        if (seconds >= RECORD_LIMIT_SECONDS) stopRecording();
      };
      session.ticker = setInterval(tick, 200);
      session.limit = setTimeout(stopRecording, RECORD_LIMIT_SECONDS * 1000);
      render();
      status('正在录音。停止后自动转写，或选择取消丢弃本次录音。');
    } catch (error) {
      cleanupCapture(session);
      if (capture !== session || session.cancelled) return;
      capture = null;
      phase = 'idle';
      render();
      const messages = {
        NotAllowedError: '未获得麦克风权限。请在浏览器站点权限中允许录音，或使用系统录音上传。',
        NotFoundError: '没有找到麦克风，请连接麦克风或上传音频。',
        NotReadableError: '麦克风不可用，可能被其他应用占用。请关闭占用后重试。',
        SecurityError: '浏览器安全策略不允许录音，请通过 HTTPS 或 localhost 访问。'
      };
      status(messages[error.name] || '无法开始录音，请使用系统录音后选择文件上传。', 'error');
    }
  }

  for (const input of [ui['audio-file'], ui['capture-file']]) {
    input.addEventListener('change', () => {
      if (phase !== 'idle') return;
      const file = input.files[0];
      if (!file) return;
      selectedFile = file;
      const other = input === ui['audio-file'] ? ui['capture-file'] : ui['audio-file'];
      other.value = '';
      ui['file-name'].textContent = `${file.name} · ${(file.size / 1024 / 1024).toFixed(2)} MB`;
      status('音频已选择，点击“上传并转写”开始。');
      render();
    });
  }
  ui.upload.addEventListener('click', () => { void transcribe(selectedFile); });
  ui.record.addEventListener('click', () => { void startRecording(); });
  ui.stop.addEventListener('click', stopRecording);
  ui.cancel.addEventListener('click', () => {
    if (uploadController) {
      status('正在取消请求…');
      uploadController.abort();
    } else {
      cancelCapture('录音已取消，本次音频已丢弃，未上传。');
    }
  });
  ui['clear-key'].addEventListener('click', () => {
    ui['api-key'].value = '';
    status('API Key 已从当前页面清除。');
    ui['api-key'].focus();
  });
  ui.copy.addEventListener('click', async () => {
    if (!ui.result.value) return;
    try {
      if (!navigator.clipboard?.writeText) throw new Error('clipboard-unavailable');
      await navigator.clipboard.writeText(ui.result.value);
      ui['copy-note'].textContent = '已复制到剪贴板。';
    } catch (error) {
      ui.result.focus();
      ui.result.select();
      ui.result.setSelectionRange(0, ui.result.value.length);
      ui['copy-note'].textContent = '浏览器不允许自动复制。已选中文字，请长按选择“复制”，或按 Ctrl/Cmd+C。';
    }
  });
  window.addEventListener('pagehide', () => {
    ui['api-key'].value = '';
    if (uploadController) uploadController.abort();
    if (capture) cancelCapture('页面已离开，录音已取消。');
  });
  document.addEventListener('visibilitychange', () => {
    if (document.hidden && (phase === 'requesting' || phase === 'recording')) {
      cancelCapture('页面进入后台，已取消录音以保护隐私。请保持页面在前台重新录音。');
    }
  });
  ui['record-progress'].max = RECORD_LIMIT_SECONDS;
  ui['record-limit'].textContent = ` / ${String(Math.floor(RECORD_LIMIT_SECONDS / 60)).padStart(2, '0')}:${String(RECORD_LIMIT_SECONDS % 60).padStart(2, '0')}`;
  ui['record-note'].textContent = `停止后自动上传；满 ${RECORD_LIMIT_SECONDS} 秒自动停止，为编码和调度预留余量。`;
  ui['transport-note'].hidden = location.protocol === 'https:';
  if (!window.isSecureContext) {
    ui['microphone-note'].textContent = '当前不是安全上下文：包括 Tailscale 内网地址在内的 HTTP 页面，浏览器仍不允许 getUserMedia 麦克风录音。请改用 HTTPS 或 localhost；也可以用手机系统录音，再从左侧上传。无需关闭浏览器安全限制。';
  } else if (!canRecord) {
    ui['microphone-note'].textContent = '当前浏览器不支持网页录音。请使用系统录音后上传，或换用支持 MediaRecorder 的浏览器。';
  } else {
    ui['microphone-note'].textContent = '支持网页录音。开始时需要允许麦克风权限；请保持页面在前台。';
  }
  render();
})();
