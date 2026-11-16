'use strict';

const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const vm = require('node:vm');

const source = readFileSync(path.join(__dirname, '../web/app.js'), 'utf8');

function browser(fetch) {
  const elements = new Map();
  function element(id) {
    if (!elements.has(id)) elements.set(id, {
      value: '', dataset: {}, files: [], children: [], listeners: {},
      addEventListener(name, callback) { this.listeners[name] = callback; },
      replaceChildren() { this.children = []; },
      focus() {},
    });
    return elements.get(id);
  }
  const context = {
    document: { getElementById: element, addEventListener() {} },
    window: { isSecureContext: true, addEventListener() {} },
    navigator: {}, location: { protocol: 'https:' },
    AbortController, setTimeout, clearTimeout, fetch,
    FormData: class {
      constructor() { this.fields = []; }
      append(...field) { this.fields.push(field); }
    },
  };
  vm.runInNewContext(source, context, { filename: 'app.js' });
  element('api-key').value = 'test-only-api-key';
  element('audio-file').files = [{ name: 'sample.wav', size: 32000 }];
  element('audio-file').listeners.change();
  element('upload').listeners.click();
  return element;
}

const settle = () => new Promise((resolve) => setImmediate(resolve));

test('same-origin upload retains Access cookies and independent ASR Bearer', async () => {
  let request;
  const ui = browser(async (url, options) => {
    request = { url, options };
    return { ok: true, json: async () => ({ text: '测试 hello', segments: [] }) };
  });
  await settle();
  assert.equal(request.url, '/v1/audio/transcriptions');
  assert.equal(request.options.credentials, 'same-origin');
  assert.equal(request.options.headers.Authorization, 'Bearer test-only-api-key');
  assert.equal(request.options.redirect, 'error');
  assert.equal(request.options.cache, 'no-store');
  assert.equal(request.options.method, 'POST');
  assert.equal(request.options.body.fields[0][0], 'file');
  assert.equal(ui('result').value, '测试 hello');
  assert.equal(ui('status').textContent, '转写完成。');
  assert.equal(ui('api-key').disabled, false);
});

test('ASR authentication failure remains an explicit error', async () => {
  const ui = browser(async () => ({ ok: false, status: 401 }));
  await settle();
  assert.match(ui('status').textContent, /API Key/);
  assert.equal(ui('status').dataset.kind, 'error');
  assert.equal(ui('api-key').disabled, false);
});

test('failed fetch restores UI without exposing credentials', async () => {
  const ui = browser(async () => { throw new TypeError('fetch failed'); });
  await settle();
  assert.match(ui('status').textContent, /转写失败/);
  assert.equal(ui('status').textContent.includes('test-only-api-key'), false);
  assert.equal(ui('api-key').disabled, false);
});
