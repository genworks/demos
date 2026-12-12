/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * Headless Chromium browser regression test for Showcase interactive controls.
 *
 * Prerequisites: Node 22.4+ (global WebSocket) and a Chromium binary (chromium, chromium-browser, or google-chrome).
 * Server: showcase/dev.lisp loads and publishes :showcase-demos into an existing Gendl server
 * without starting HTTP or choosing a port; the public Gendl images serve HTTP on port 9080.
 * See README.md for the throwaway container command (mapping container 9080 to host 19092).
 *
 * Usage:
 *   SHOWCASE_URL=http://127.0.0.1:19092 node ci/showcase-browser-test.mjs
 *   SHOWCASE_URL=http://127.0.0.1:19092 node ci/showcase-browser-test.mjs --only=enter-retype,lost-reply-after-apply,resend-focused-editing
 */

import { spawn } from 'node:child_process';
import fs from 'node:fs/promises';
import fsSync from 'node:fs';
import assert from 'node:assert/strict';

const BASE = (process.env.SHOWCASE_URL || 'http://127.0.0.1:9080').replace(/\/+$/, '');
const ONLY_ARG = process.argv.find((a) => a.startsWith('--only='));
const ONLY = ONLY_ARG ? new Set(ONLY_ARG.slice(7).split(',').map((s) => s.trim()).filter(Boolean)) : null;
const want = (tag) => !ONLY || ONLY.has(tag);
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const ALL_SLUGS = [
  'devotional-sanctuary',
  'arcology-metropolis',
  'turbine-rotor',
  'swept-wing',
  'cable-stayed-bridge',
  'planetary-gear-stage',
  'bevel-differential',
  'ventilated-disc-brake',
  'double-wishbone-suspension',
  'swiss-watch-cal431',
];

function findChromium() {
  for (const cand of ['/usr/bin/chromium', '/usr/bin/chromium-browser', '/usr/bin/google-chrome']) {
    if (fsSync.existsSync(cand)) return cand;
  }
  return 'chromium';
}

async function waitPort(profile) {
  for (let i = 0; i < 120; i++) {
    try {
      const [p] = fsSync.readFileSync(`${profile}/DevToolsActivePort`, 'utf8').split('\n');
      if (Number(p) > 0) return Number(p);
    } catch {}
    await sleep(100);
  }
  throw new Error('Chromium DevToolsActivePort timeout');
}

async function connectCdp(wsUrl) {
  const ws = new WebSocket(wsUrl);
  await new Promise((res, rej) => { ws.onopen = res; ws.onerror = rej; });
  let msgId = 0;
  const pending = new Map();
  const listeners = new Map();
  const consoleErrors = [];
  const failedRequests = [];
  const reqUrlById = new Map();

  ws.onmessage = (m) => {
    const msg = JSON.parse(m.data);
    if (msg.id && pending.has(msg.id)) {
      pending.get(msg.id)(msg);
      pending.delete(msg.id);
      return;
    }
    if (msg.method === 'Runtime.consoleAPICalled' && msg.params.type === 'error') {
      consoleErrors.push(msg.params.args.map((a) => a.value ?? a.description ?? a.type).join(' '));
    } else if (msg.method === 'Runtime.exceptionThrown') {
      const d = msg.params.exceptionDetails || {};
      consoleErrors.push(d.exception?.description || d.text || 'Runtime.exceptionThrown');
    } else if (msg.method === 'Network.requestWillBeSent') {
      reqUrlById.set(msg.params.requestId, msg.params.request?.url || msg.params.requestId);
    } else if (msg.method === 'Network.responseReceived') {
      const r = msg.params.response || {};
      if (r.status >= 400) failedRequests.push({ url: r.url, status: r.status });
    } else if (msg.method === 'Network.loadingFailed') {
      failedRequests.push({ url: reqUrlById.get(msg.params.requestId) || msg.params.requestId, err: msg.params.errorText || 'failed' });
    }
    const fns = listeners.get(msg.method);
    if (fns) {
      for (const fn of fns) fn(msg.params);
    }
  };

  const send = (method, params = {}) => new Promise((res, rej) => {
    const id = ++msgId;
    pending.set(id, (resp) => {
      if (resp.error) rej(new Error(`${method}: ${JSON.stringify(resp.error)}`));
      else res(resp.result);
    });
    ws.send(JSON.stringify({ id, method, params }));
  });
  const on = (method, fn) => {
    if (!listeners.has(method)) listeners.set(method, new Set());
    listeners.get(method).add(fn);
    return () => listeners.get(method)?.delete(fn);
  };
  const evalJS = async (expression) => {
    const r = await send('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true });
    if (r?.exceptionDetails) {
      throw new Error('evalJS error: ' + JSON.stringify(r.exceptionDetails));
    }
    return r?.result?.value;
  };
  await send('Page.enable');
  await send('Runtime.enable');
  await send('Network.enable');
  return { ws, send, on, evalJS, consoleErrors, failedRequests };
}

async function waitFor(evalJS, expr, timeoutMs = 45000, label = 'condition') {
  const deadline = Date.now() + timeoutMs;
  let last = null;
  while (Date.now() < deadline) {
    try {
      last = await evalJS(expr);
      if (last && last.ok) return last;
    } catch {}
    await sleep(60);
  }
  throw new Error(`Timed out waiting for ${label}: ${JSON.stringify(last)}`);
}

async function openDemo(cdp, slug) {
  await cdp.send('Page.navigate', { url: `${BASE}/demo/${slug}` });
  await waitFor(cdp.evalJS, `(() => {
    var f = document.getElementById('sc-controls-form');
    var ok = Boolean(f && window.gdlAjax && f.querySelectorAll('input').length > 0);
    return ok ? { ok: true } : { ok: false, href: location.href, ready: document.readyState, body: (document.body?.innerText || '').slice(0, 120) };
  })()`, 45000, `openDemo ${slug}`);
  await sleep(250);
}

async function reloadAndWait(cdp) {
  await cdp.send('Page.reload', {});
  await sleep(250);
  await waitFor(cdp.evalJS, `(() => {
    var f = document.getElementById('sc-controls-form');
    return { ok: Boolean(f && window.gdlAjax && f.querySelectorAll('input').length > 0) };
  })()`, 45000, 'reload');
  await sleep(200);
}

async function waitAjaxIdle(cdp, timeoutMs = 45000) {
  await waitFor(cdp.evalJS, `(() => {
    var ov = document.getElementById('demo-busy-overlay');
    var vis = ov && ov.style.display === 'block';
    return { ok: !vis };
  })()`, timeoutMs, 'ajax idle');
  await sleep(80);
}

async function waitQueueIdle(cdp, timeoutMs = 45000) {
  await waitFor(cdp.evalJS, `(() => ({
    ok: typeof window.__scIsQueueIdle === 'function'
      ? window.__scIsQueueIdle()
      : !(document.getElementById('demo-busy-overlay')?.style?.display === 'block')
  }))()`, timeoutMs, 'queue idle');
  await sleep(80);
}

async function installAjaxProbe(cdp) {
  await cdp.evalJS(`(() => {
    if (window.__scProbeInstalled) {
      window.__scProbe = { total: 0, inFlight: 0, maxInFlight: 0, posts: [] };
      return true;
    }
    window.__scProbeInstalled = true;
    window.__scProbe = { total: 0, inFlight: 0, maxInFlight: 0, posts: [] };
    var origSend = XMLHttpRequest.prototype.send;
    XMLHttpRequest.prototype.send = function (body) {
      if (this._gdlAjax) {
        var p = window.__scProbe;
        p.total++;
        p.inFlight++;
        if (p.inFlight > p.maxInFlight) p.maxInFlight = p.inFlight;
        p.posts.push(String(body || ''));
        this.addEventListener('loadend', function () {
          p.inFlight = Math.max(0, p.inFlight - 1);
        });
      }
      return origSend.apply(this, arguments);
    };
    return true;
  })()`);
}

async function pressKey(cdp, key, code, keyCode, modifiers = 0) {
  await cdp.send('Input.dispatchKeyEvent', { type: 'keyDown', key, code, windowsVirtualKeyCode: keyCode, modifiers });
  await cdp.send('Input.dispatchKeyEvent', { type: 'keyUp', key, code, windowsVirtualKeyCode: keyCode, modifiers });
}

async function selectAndType(cdp, value) {
  await cdp.send('Input.dispatchKeyEvent', { type: 'keyDown', key: 'a', code: 'KeyA', windowsVirtualKeyCode: 65, modifiers: 2 });
  await cdp.send('Input.dispatchKeyEvent', { type: 'keyUp', key: 'a', code: 'KeyA', windowsVirtualKeyCode: 65, modifiers: 2 });
  for (const ch of String(value)) {
    await cdp.send('Input.dispatchKeyEvent', { type: 'keyDown', text: ch, unmodifiedText: ch, key: ch });
    await cdp.send('Input.dispatchKeyEvent', { type: 'keyUp', key: ch });
  }
}

async function focusField(cdp, idx) {
  return cdp.evalJS(`(() => {
    var inputs = document.querySelectorAll('#sc-controls-form input[type="number"], #sc-controls-form input[type="text"]');
    var el = inputs[${idx}];
    if (!el) return null;
    el.focus();
    el.select();
    return el.id;
  })()`);
}

async function readState(cdp, idx = 0, paramKey = 'outer_diameter') {
  return cdp.evalJS(`(() => {
    var inputs = document.querySelectorAll('#sc-controls-form input[type="number"], #sc-controls-form input[type="text"]');
    var el = inputs[${idx}];
    var a = document.querySelector('a[href*="export.stl"]');
    var stlVal = null;
    if (a) {
      var u = new URL(a.href, location.origin);
      stlVal = u.searchParams.get(${JSON.stringify(paramKey)});
    }
    return {
      id: el?.id || null,
      field: el?.value || null,
      activeId: document.activeElement?.id || null,
      stlVal: stlVal,
      lastPosted: el?.dataset?.scLastPosted ?? null,
      lastSubmitted: el?.dataset?.scLastSubmitted ?? null,
    };
  })()`);
}

async function testEnterRetype(cdp) {
  // Sequence 1: Disc brake: 330 -> Enter -> settle -> 310 -> Tab -> check STL + reload
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  await focusField(cdp, 0);
  await selectAndType(cdp, '330');
  await pressKey(cdp, 'Enter', 'Enter', 13);
  await waitAjaxIdle(cdp);

  await focusField(cdp, 0);
  await selectAndType(cdp, '310');
  await pressKey(cdp, 'Tab', 'Tab', 9);
  await waitAjaxIdle(cdp);

  const postsCount = await cdp.evalJS('window.__scProbe.total');
  const beforeReload = await readState(cdp, 0, 'disc_diameter');
  await reloadAndWait(cdp);
  const afterReload = await readState(cdp, 0, 'disc_diameter');

  assert.equal(postsCount, 2, `Disc brake expected 2 posts (330 then 310), got ${postsCount}`);
  assert.equal(Number(beforeReload.field), 310, `Disc brake field expected 310, got ${beforeReload.field}`);
  assert.equal(Number(beforeReload.stlVal), 310, `Disc brake STL expected 310, got ${beforeReload.stlVal}`);
  assert.equal(Number(afterReload.field), 310, `Disc brake reload expected 310, got ${afterReload.field}`);

  // Sequence 2: Temple (devotional-sanctuary): 12 -> Enter -> settle -> 11.0 -> click heading -> check reload
  await openDemo(cdp, 'devotional-sanctuary');
  await installAjaxProbe(cdp);
  await focusField(cdp, 0);
  await selectAndType(cdp, '12');
  await pressKey(cdp, 'Enter', 'Enter', 13);
  await waitAjaxIdle(cdp);

  await focusField(cdp, 0);
  await selectAndType(cdp, '11.0');
  const h1Center = await cdp.evalJS(`(() => {
    var h = document.querySelector('h1');
    var r = h.getBoundingClientRect();
    return { x: r.left + r.width * 0.5, y: r.top + r.height * 0.5 };
  })()`);
  await cdp.send('Input.dispatchMouseEvent', { type: 'mousePressed', x: h1Center.x, y: h1Center.y, button: 'left', clickCount: 1 });
  await cdp.send('Input.dispatchMouseEvent', { type: 'mouseReleased', x: h1Center.x, y: h1Center.y, button: 'left', clickCount: 1 });
  await waitAjaxIdle(cdp);

  const templePosts = await cdp.evalJS('window.__scProbe.total');
  const templeBefore = await readState(cdp, 0, 'sanctum_width');
  await reloadAndWait(cdp);
  const templeAfter = await readState(cdp, 0, 'sanctum_width');

  assert.equal(templePosts, 2, `Temple expected 2 posts (12 then 11.0), got ${templePosts}`);
  assert.equal(Number(templeBefore.field), 11, `Temple field expected 11, got ${templeBefore.field}`);
  assert.equal(Number(templeBefore.stlVal), 11, `Temple STL expected 11, got ${templeBefore.stlVal}`);
  assert.equal(Number(templeAfter.field), 11, `Temple reload expected 11, got ${templeAfter.field}`);

  console.log(`ENTER_RETYPE_PASS: disc=${afterReload.field}/${beforeReload.stlVal} posts=${postsCount} temple=${templeAfter.field}/${templeBefore.stlVal} posts=${templePosts}`);
}

async function testReloadMidflight(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  const pausedIds = [];
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax')) {
      pausedIds.push(ev.requestId);
    } else {
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    }
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Response' }] });

  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '330');
    await pressKey(cdp, 'Tab', 'Tab', 9);
    await waitFor(async () => ({ ok: pausedIds.length >= 1 }), 'true', 5000, 'first in-flight paused');

    // Edit second control (vane_count -> 30) while first post is in flight
    await focusField(cdp, 2);
    await selectAndType(cdp, '30');
    await pressKey(cdp, 'Tab', 'Tab', 9);

    const hasPending = await cdp.evalJS(`(() => {
      var v = document.querySelectorAll('#sc-controls-form input[type="number"]')[2];
      return Boolean(v && window.__scHasPendingPost && window.__scHasPendingPost(v.id));
    })()`);
    assert.equal(hasPending, true, 'Expected vane_count=30 queued while disc_diameter=330 is in flight');

    // Disable interception, continue the first request, and reload immediately (reload drops queued un-dispatched edits cleanly)
    const reloadPromise = cdp.send('Page.reload', {});
    for (const rid of pausedIds.splice(0)) {
      await cdp.send('Fetch.continueRequest', { requestId: rid }).catch(() => {});
    }
    await cdp.send('Fetch.disable');
    await reloadPromise;
    await sleep(400);
    await waitFor(cdp.evalJS, `(() => {
      var f = document.getElementById('sc-controls-form');
      return { ok: Boolean(f && f.querySelectorAll('input').length > 0) };
    })()`, 45000, 'reload after midflight');
    await sleep(250);
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const s0 = await readState(cdp, 0, 'disc_diameter');
  const s2 = await readState(cdp, 2, 'vane_count');
  await reloadAndWait(cdp);
  const s2Again = await readState(cdp, 2, 'vane_count');
  assert.equal(Number(s0.field), 330, `Midflight reload field0 expected 330, got ${s0.field}`);
  assert.equal(Number(s2.field), 24, `Midflight reload drops queued vane_count (expected 24), got ${s2.field}`);
  assert.equal(Number(s2.stlVal), 24, `Midflight reload STL vane_count expected 24, got ${s2.stlVal}`);
  assert.equal(Number(s2Again.field), 24, `Follow-up reload vane_count expected 24, got ${s2Again.field}`);
  console.log(`RELOAD_MIDFLIGHT_PASS: field0=${s0.field} vane=${s2.field}/${s2Again.field} stl_vane=${s2.stlVal}`);
}

async function testInflightTimeout(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  await cdp.evalJS('window.__scInFlightTimeoutMs = 1200');
  let hungCount = 0;
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax')) {
      hungCount++;
      if (hungCount === 1) {
        // Restore default timeout for subsequent posts before holding request #1
        await cdp.evalJS('window.__scInFlightTimeoutMs = 120000').catch(() => {});
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    } else {
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    }
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Request' }] });

  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '350');
    await pressKey(cdp, 'Tab', 'Tab', 9);
    await sleep(80);
    // Queue vane_count=28 behind the hung first request
    await focusField(cdp, 2);
    await selectAndType(cdp, '28');
    await pressKey(cdp, 'Tab', 'Tab', 9);

    await waitAjaxIdle(cdp, 20000);
    await cdp.send('Fetch.disable');
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const s0 = await readState(cdp, 0, 'disc_diameter');
  const s2 = await readState(cdp, 2, 'vane_count');
  await reloadAndWait(cdp);
  const s0After = await readState(cdp, 0, 'disc_diameter');
  const s2After = await readState(cdp, 2, 'vane_count');
  const failures = [];
  if (Number(s0.field) !== 350) failures.push(`field0=${s0.field}!=350`);
  if (Number(s0.stlVal) !== 350) failures.push(`stl0=${s0.stlVal}!=350`);
  if (Number(s0After.field) !== 350) failures.push(`reload0=${s0After.field}!=350`);
  if (Number(s2.field) !== 28) failures.push(`vane=${s2.field}!=28`);
  if (Number(s2After.field) !== 28) failures.push(`reloadVane=${s2After.field}!=28`);
  if (Number(s2After.stlVal) !== 28) failures.push(`stlVane=${s2After.stlVal}!=28`);
  if (hungCount !== 3) failures.push(`requests=${hungCount}!=3`);
  assert.equal(failures.length, 0, `INFLIGHT_TIMEOUT_FAIL: ${failures.join(', ')}`);
  console.log(`INFLIGHT_TIMEOUT_PASS: disc=${s0After.field}/${s0.stlVal} vane=${s2After.field}/${s2After.stlVal} requests=${hungCount}`);
}

async function testLostPostResend(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  // Fail both the initial post and the one-shot automatic retry, then verify manual Enter recovers
  let failBudget = 2;
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax') && failBudget > 0) {
      failBudget--;
      await cdp.send('Fetch.failRequest', { requestId: ev.requestId, errorReason: 'Failed' }).catch(() => {});
    } else {
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    }
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Request' }] });

  const failures = [];
  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '330');
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitAjaxIdle(cdp);
    await cdp.send('Fetch.disable');

    const mid = await readState(cdp, 0, 'disc_diameter');
    if (Number(mid.field) !== 330) failures.push(`midField=${mid.field}!=330`);
    if (Number(mid.stlVal) !== 310) failures.push(`midStl=${mid.stlVal}!=310`);

    // Now press Enter on the same field without editing; unknown state must resend 330
    await focusField(cdp, 0);
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitAjaxIdle(cdp);
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const postsTotal = await cdp.evalJS('window.__scProbe.total');
  const end = await readState(cdp, 0, 'disc_diameter');
  await reloadAndWait(cdp);
  const rel = await readState(cdp, 0, 'disc_diameter');
  if (Number(end.field) !== 330) failures.push(`endField=${end.field}!=330`);
  if (Number(end.stlVal) !== 330) failures.push(`endStl=${end.stlVal}!=330`);
  if (Number(rel.field) !== 330) failures.push(`reloadField=${rel.field}!=330`);
  if (postsTotal !== 3) failures.push(`posts=${postsTotal}!=3`);
  assert.equal(failures.length, 0, `LOST_POST_RESEND_FAIL: ${failures.join(', ')}`);
  console.log(`LOST_POST_RESEND_PASS: posts=${postsTotal} stl=${end.stlVal} reload=${rel.field}`);
}

async function readViewSnapshot(cdp) {
  return cdp.evalJS(`(() => {
    var readCard = Array.from(document.querySelectorAll('h3'))
      .find((h) => h.textContent.includes('Live Derived Engineering Readouts'))
      ?.closest('div.bg-white');
    var vpBox = document.querySelector('div[style*="height: 540px"]');
    var toolbar = document.querySelector('[data-sc-refresh-serial]');
    var ov = document.getElementById('demo-busy-overlay');
    return {
      readouts: readCard ? readCard.innerText.replace(/\s+/g, ' ').trim() : '',
      vpHtml: vpBox ? vpBox.innerHTML : '',
      refreshSerial: toolbar ? toolbar.getAttribute('data-sc-refresh-serial') : null,
      overlayVisible: Boolean(ov && ov.style.display === 'block'),
      sentinelIntact: Boolean(vpBox && vpBox.firstElementChild && vpBox.firstElementChild.__scUnchangedSentinel === 'ok'),
    };
  })()`);
}

async function measureNextAjaxReply(cdp, actionFn) {
  const ajaxReqIds = new Set();
  const sizes = [];
  const offReq = cdp.on('Network.requestWillBeSent', (ev) => {
    if (ev.request?.url?.includes('/gdlAjax')) ajaxReqIds.add(ev.requestId);
  });
  const offFin = cdp.on('Network.loadingFinished', async (ev) => {
    if (!ajaxReqIds.has(ev.requestId)) return;
    const body = await cdp.send('Network.getResponseBody', { requestId: ev.requestId }).catch(() => null);
    sizes.push(body ? Buffer.byteLength(body.body || '', body.base64Encoded ? 'base64' : 'utf8') : (ev.encodedDataLength || 0));
  });
  try {
    await actionFn();
    await waitAjaxIdle(cdp, 20000);
    await sleep(80);
    return sizes;
  } finally {
    offReq();
    offFin();
  }
}

async function testLostReplyAfterApply(cdp) {
  // Posting an unchanged value must yield only small sync replies (<2000 B), keep refreshSerial unchanged, and leave the viewport DOM node intact.
  await openDemo(cdp, 'ventilated-disc-brake');
  await cdp.evalJS(`(() => {
    var vpBox = document.querySelector('div[style*="height: 540px"]');
    if (vpBox && vpBox.firstElementChild) vpBox.firstElementChild.__scUnchangedSentinel = 'ok';
    return true;
  })()`);
  const beforeUnchangedSnap = await readViewSnapshot(cdp);
  assert.ok(beforeUnchangedSnap.vpHtml.length > 50, 'Expected non-empty viewport scene markup before 310.0 post');
  assert.ok(beforeUnchangedSnap.refreshSerial !== null, 'Expected data-sc-refresh-serial attribute on viewport toolbar');
  assert.equal(beforeUnchangedSnap.sentinelIntact, true, 'Expected viewport DOM sentinel armed before 310.0 post');
  const unchangedSizes = await measureNextAjaxReply(cdp, async () => {
    await focusField(cdp, 0);
    await selectAndType(cdp, '310.0');
    await pressKey(cdp, 'Tab', 'Tab', 9);
  });
  const unchangedSnap = await readViewSnapshot(cdp);
  assert.ok(unchangedSizes.length >= 1, `Expected >=1 /gdlAjax reply for unchanged 310.0 post, got ${unchangedSizes.length}`);
  assert.ok(unchangedSizes.every((b) => b < 2000),
            `Expected all unchanged 310.0 replies < 2000 B (no view refresh), got [${unchangedSizes.join(', ')}]`);
  assert.equal(unchangedSnap.refreshSerial, beforeUnchangedSnap.refreshSerial, 'Expected unchanged 310.0 post not to bump view-refresh-serial');
  assert.equal(unchangedSnap.sentinelIntact, true, 'Expected unchanged 310.0 post not to replace viewport DOM node');
  assert.equal(unchangedSnap.vpHtml, beforeUnchangedSnap.vpHtml, 'Expected unchanged 310.0 post not to alter viewport scene markup');

  // Cases 1-3: Reply lost AFTER server applied 330, then visitor sets field back to 310 (Tab / Enter).
  const results = [];
  const failures = [];
  for (const kind of ['timeout', 'reset', '502']) {
    for (const dropBudgetStart of [1, 2]) {
      await openDemo(cdp, 'ventilated-disc-brake');
      const initSnap = await readViewSnapshot(cdp);
      if (kind === 'timeout') await cdp.evalJS('window.__scInFlightTimeoutMs = 1200');
      let sentCount = 0;
      let droppedCount = 0;
      let retryMarkedCount = 0;
      const dropNetworkIds = new Set();
      const ajaxReqIds = new Set();
      const resendReplyBytes = [];
      const offReq = cdp.on('Network.requestWillBeSent', (ev) => {
        if (ev.request?.url?.includes('/gdlAjax')) ajaxReqIds.add(ev.requestId);
      });
      const offFin = cdp.on('Network.loadingFinished', async (ev) => {
        if (!ajaxReqIds.has(ev.requestId)) return;
        const body = await cdp.send('Network.getResponseBody', { requestId: ev.requestId }).catch(() => null);
        resendReplyBytes.push(body ? Buffer.byteLength(body.body || '', body.base64Encoded ? 'base64' : 'utf8') : (ev.encodedDataLength || 0));
      });
      const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
        if (!ev.request.url.includes('/gdlAjax')) {
          await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
          return;
        }
        const isResponseStage = ev.responseStatusCode !== undefined || ev.responseErrorReason !== undefined;
        if (!isResponseStage) {
          sentCount++;
          if (ev.request.url.includes('showcase-retry') ||
              (ev.request.postData && ev.request.postData.includes('showcase-retry'))) {
            retryMarkedCount++;
          }
          if (sentCount <= dropBudgetStart && ev.networkId) {
            dropNetworkIds.add(ev.networkId);
          }
          if (kind === 'timeout' && sentCount >= dropBudgetStart) {
            await cdp.evalJS('window.__scInFlightTimeoutMs = 120000').catch(() => {});
          }
          await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
          return;
        }
        if (ev.networkId && dropNetworkIds.has(ev.networkId)) {
          dropNetworkIds.delete(ev.networkId);
          droppedCount++;
          if (kind === 'timeout') {
            // Hold Response indefinitely so browser aborts after server applied 330
            return;
          }
          if (kind === 'reset') {
            await cdp.send('Fetch.failRequest', { requestId: ev.requestId, errorReason: 'ConnectionReset' }).catch(() => {});
            return;
          }
          if (kind === '502') {
            await cdp.send('Fetch.fulfillRequest', {
              requestId: ev.requestId,
              responseCode: 502,
              responseHeaders: [{ name: 'Content-Type', value: 'text/plain' }],
              body: Buffer.from('Bad Gateway').toString('base64'),
            }).catch(() => {});
            return;
          }
        }
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
      });
      await cdp.send('Fetch.enable', {
        patterns: [
          { urlPattern: '*/gdlAjax*', requestStage: 'Request' },
          { urlPattern: '*/gdlAjax*', requestStage: 'Response' },
        ],
      });

      try {
        await focusField(cdp, 0);
        await selectAndType(cdp, '330');
        await pressKey(cdp, kind === '502' ? 'Enter' : 'Tab', kind === '502' ? 'Enter' : 'Tab', kind === '502' ? 13 : 9);
        await waitAjaxIdle(cdp, 20000);

        if (dropBudgetStart === 1) {
          await sleep(80);
          const mid = await readState(cdp, 0, 'disc_diameter');
          const midSnap = await readViewSnapshot(cdp);
          const fullViewOk = resendReplyBytes.some((b) => b > 50000);
          if (Number(mid.field) !== 330 || Number(mid.stlVal) !== 330 ||
              midSnap.readouts === initSnap.readouts ||
              midSnap.vpHtml === initSnap.vpHtml ||
              !fullViewOk) {
            failures.push(`${kind}x1-resend(field=${mid.field},stl=${mid.stlVal},readoutsSame=${midSnap.readouts === initSnap.readouts},vpChanged=${midSnap.vpHtml !== initSnap.vpHtml},bytes=${resendReplyBytes.join(',')})`);
          }
        }

        // Visitor now sets the field back to its earlier value 310
        await focusField(cdp, 0);
        await selectAndType(cdp, '310');
        if (kind === '502') {
          await pressKey(cdp, 'Enter', 'Enter', 13);
        } else {
          await pressKey(cdp, 'Tab', 'Tab', 9);
        }
        await waitAjaxIdle(cdp, 20000);
        await cdp.send('Fetch.disable');
      } finally {
        offFetch();
        offReq();
        offFin();
        await cdp.send('Fetch.disable').catch(() => {});
      }

      const pre = await readState(cdp, 0, 'disc_diameter');
      await reloadAndWait(cdp);
      const rel = await readState(cdp, 0, 'disc_diameter');
      if (droppedCount !== dropBudgetStart || retryMarkedCount < 1) {
        failures.push(`${kind}x${dropBudgetStart}-counts(dropped=${droppedCount}!=${dropBudgetStart},retry=${retryMarkedCount})`);
      }
      if (Number(pre.field) !== 310 || Number(pre.stlVal) !== 310 || Number(rel.field) !== 310) {
        failures.push(`${kind}x${dropBudgetStart}(field=${pre.field},stl=${pre.stlVal},reload=${rel.field})`);
      }
      results.push(`${kind}x${dropBudgetStart}=${pre.field}/${pre.stlVal}/${rel.field}(d${droppedCount},r${retryMarkedCount})`);
    }
  }

  // Settling-post A: 330 applied server-side, reply lost while visitor is actively editing field ->
  // auto-resend is skipped in drainQueue, then visitor finishes typing 330 + Tab -> must still refresh full view.
  {
    await openDemo(cdp, 'ventilated-disc-brake');
    const initSnap = await readViewSnapshot(cdp);
    let firstReqId = null;
    let droppedA = 0;
    let retryA = 0;
    const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
      if (!ev.request.url.includes('/gdlAjax')) {
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      const isResponseStage = ev.responseStatusCode !== undefined || ev.responseErrorReason !== undefined;
      if (!isResponseStage) {
        if (ev.request.url.includes('showcase-retry') ||
            (ev.request.postData && ev.request.postData.includes('showcase-retry'))) {
          retryA++;
        }
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      if (!firstReqId) {
        firstReqId = ev.requestId;
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    });
    await cdp.send('Fetch.enable', {
      patterns: [
        { urlPattern: '*/gdlAjax*', requestStage: 'Request' },
        { urlPattern: '*/gdlAjax*', requestStage: 'Response' },
      ],
    });
    let settleBytes = [];
    let overlayAfterFail = true;
    try {
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitFor(() => ({ ok: Boolean(firstReqId) }), '', 15000, 'Seq A first reply');
      // Visitor returns and edits field before failing response lands
      await focusField(cdp, 0);
      await selectAndType(cdp, '33');
      droppedA++;
      await cdp.send('Fetch.failRequest', { requestId: firstReqId, errorReason: 'ConnectionReset' });
      await waitQueueIdle(cdp, 20000);
      overlayAfterFail = (await readViewSnapshot(cdp)).overlayVisible;

      settleBytes = await measureNextAjaxReply(cdp, async () => {
        await focusField(cdp, 0);
        await selectAndType(cdp, '330');
        await pressKey(cdp, 'Tab', 'Tab', 9);
      });
      await cdp.send('Fetch.disable');
    } finally {
      offFetch();
      await cdp.send('Fetch.disable').catch(() => {});
    }
    const afterA = await readState(cdp, 0, 'disc_diameter');
    const snapA = await readViewSnapshot(cdp);
    await reloadAndWait(cdp);
    const relA = await readState(cdp, 0, 'disc_diameter');
    if (overlayAfterFail) failures.push('seqA-overlay-stuck');
    if (droppedA !== 1 || retryA < 1) failures.push(`seqA-counts(d=${droppedA},r=${retryA})`);
    if (Number(afterA.field) !== 330 || Number(afterA.stlVal) !== 330 ||
        snapA.readouts === initSnap.readouts || Number(relA.field) !== 330 ||
        !settleBytes.some((b) => b > 50000)) {
      failures.push(`seqA(field=${afterA.field},stl=${afterA.stlVal},readoutsSame=${snapA.readouts === initSnap.readouts},reload=${relA.field},bytes=${settleBytes.join(',')})`);
    }
    results.push(`seqA=${afterA.field}/${afterA.stlVal}/${relA.field}(d${droppedA},r${retryA})`);
  }

  // Settling-post B: 330 applied server-side, reply held in flight while visitor queues 340 then back to 330 ->
  // no auto-resend queued because pendingQueue has id, then queued 330 must still refresh full view.
  {
    await openDemo(cdp, 'ventilated-disc-brake');
    const initSnap = await readViewSnapshot(cdp);
    let heldReqId = null;
    let droppedB = 0;
    let retryB = 0;
    const ajaxNetIds = new Set();
    const replyBytes = [];
    const offReq = cdp.on('Network.requestWillBeSent', (ev) => {
      if (ev.request?.url?.includes('/gdlAjax')) ajaxNetIds.add(ev.requestId);
    });
    const offFin = cdp.on('Network.loadingFinished', async (ev) => {
      if (!ajaxNetIds.has(ev.requestId)) return;
      const body = await cdp.send('Network.getResponseBody', { requestId: ev.requestId }).catch(() => null);
      replyBytes.push(body ? Buffer.byteLength(body.body || '', body.base64Encoded ? 'base64' : 'utf8') : (ev.encodedDataLength || 0));
    });
    const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
      if (!ev.request.url.includes('/gdlAjax')) {
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      const isResponseStage = ev.responseStatusCode !== undefined || ev.responseErrorReason !== undefined;
      if (!isResponseStage) {
        if (ev.request.url.includes('showcase-retry') ||
            (ev.request.postData && ev.request.postData.includes('showcase-retry'))) {
          retryB++;
        }
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      if (!heldReqId) {
        heldReqId = ev.requestId;
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    });
    await cdp.send('Fetch.enable', {
      patterns: [
        { urlPattern: '*/gdlAjax*', requestStage: 'Request' },
        { urlPattern: '*/gdlAjax*', requestStage: 'Response' },
      ],
    });
    try {
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitFor(() => ({ ok: Boolean(heldReqId) }), '', 15000, 'Seq B held reply');
      // Queue 340 then back to 330 on the same control while initial 330 is still in flight
      await focusField(cdp, 0);
      await selectAndType(cdp, '340');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      droppedB++;
      await cdp.send('Fetch.failRequest', { requestId: heldReqId, errorReason: 'ConnectionReset' });
      await waitQueueIdle(cdp, 20000);
      await cdp.send('Fetch.disable');
    } finally {
      offFetch();
      offReq();
      offFin();
      await cdp.send('Fetch.disable').catch(() => {});
    }
    const afterB = await readState(cdp, 0, 'disc_diameter');
    const snapB = await readViewSnapshot(cdp);
    await reloadAndWait(cdp);
    const relB = await readState(cdp, 0, 'disc_diameter');
    if (snapB.overlayVisible) failures.push('seqB-overlay-stuck');
    if (droppedB !== 1 || retryB < 1) failures.push(`seqB-counts(d=${droppedB},r=${retryB})`);
    if (Number(afterB.field) !== 330 || Number(afterB.stlVal) !== 330 ||
        snapB.readouts === initSnap.readouts || Number(relB.field) !== 330 ||
        !replyBytes.some((b) => b > 50000)) {
      failures.push(`seqB(field=${afterB.field},stl=${afterB.stlVal},readoutsSame=${snapB.readouts === initSnap.readouts},reload=${relB.field},bytes=${replyBytes.join(',')})`);
    }
    results.push(`seqB=${afterB.field}/${afterB.stlVal}/${relB.field}(d${droppedB},r${retryB})`);
  }

  // Cross-control refresh clears stale scReplyLost on A when B triggers a full view refresh.
  {
    await openDemo(cdp, 'ventilated-disc-brake');
    let sentC = 0;
    let droppedC = 0;
    let retryC = 0;
    const dropIds = new Set();
    const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
      if (!ev.request.url.includes('/gdlAjax')) {
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      const isResponseStage = ev.responseStatusCode !== undefined || ev.responseErrorReason !== undefined;
      if (!isResponseStage) {
        sentC++;
        if (ev.request.url.includes('showcase-retry') ||
            (ev.request.postData && ev.request.postData.includes('showcase-retry'))) {
          retryC++;
        }
        if (sentC <= 2 && ev.networkId) dropIds.add(ev.networkId);
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      if (ev.networkId && dropIds.has(ev.networkId)) {
        dropIds.delete(ev.networkId);
        droppedC++;
        await cdp.send('Fetch.failRequest', { requestId: ev.requestId, errorReason: 'ConnectionReset' }).catch(() => {});
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    });
    await cdp.send('Fetch.enable', {
      patterns: [
        { urlPattern: '*/gdlAjax*', requestStage: 'Request' },
        { urlPattern: '*/gdlAjax*', requestStage: 'Response' },
      ],
    });
    try {
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitQueueIdle(cdp, 20000);
      await cdp.send('Fetch.disable');
    } finally {
      offFetch();
      await cdp.send('Fetch.disable').catch(() => {});
    }
    const lostBeforeB = await cdp.evalJS(`(() => {
      var el = document.querySelectorAll('#sc-controls-form input[type="number"], #sc-controls-form input[type="text"]')[0];
      return el?.dataset?.scReplyLost || null;
    })()`);
    const bRefreshBytes = await measureNextAjaxReply(cdp, async () => {
      await focusField(cdp, 1);
      await selectAndType(cdp, '30');
      await pressKey(cdp, 'Tab', 'Tab', 9);
    });
    const lostAfterB = await cdp.evalJS(`(() => {
      var el = document.querySelectorAll('#sc-controls-form input[type="number"], #sc-controls-form input[type="text"]')[0];
      return el?.dataset?.scReplyLost || null;
    })()`);
    await cdp.evalJS(`(() => {
      var vpBox = document.querySelector('div[style*="height: 540px"]');
      if (vpBox && vpBox.firstElementChild) vpBox.firstElementChild.__scUnchangedSentinel = 'ok';
      return true;
    })()`);
    const snapBeforeA2 = await readViewSnapshot(cdp);
    let aSameRetryPosts = 0;
    const offReqA2 = cdp.on('Network.requestWillBeSent', (ev) => {
      const u = ev.request?.url || '';
      const pd = ev.request?.postData || '';
      if (u.includes('/gdlAjax') && (u.includes('showcase-retry') || pd.includes('showcase-retry'))) {
        aSameRetryPosts++;
      }
    });
    let aSameBytes = [];
    try {
      aSameBytes = await measureNextAjaxReply(cdp, async () => {
        await focusField(cdp, 0);
        await selectAndType(cdp, '330');
        await pressKey(cdp, 'Tab', 'Tab', 9);
      });
    } finally {
      offReqA2();
    }
    const snapAfterA2 = await readViewSnapshot(cdp);
    if (droppedC !== 2 || retryC !== 1 || lostBeforeB !== '1' ||
        !bRefreshBytes.some((b) => b > 50000) || lostAfterB !== null ||
        aSameRetryPosts !== 0 || !aSameBytes.length || !aSameBytes.every((b) => b < 2000) ||
        snapAfterA2.refreshSerial !== snapBeforeA2.refreshSerial || !snapAfterA2.sentinelIntact) {
      failures.push(`crossCtrl(d=${droppedC},r=${retryC},lostBeforeB=${lostBeforeB},bMax=${Math.max(0, ...bRefreshBytes)},lostAfterB=${lostAfterB},aRetry=${aSameRetryPosts},aBytes=${aSameBytes.join(',')},serial=${snapBeforeA2.refreshSerial}->${snapAfterA2.refreshSerial},sentinel=${snapAfterA2.sentinelIntact})`);
    }
    results.push(`crossCtrl=d${droppedC}/r${retryC}/aMax${Math.max(0, ...aSameBytes)}`);
  }

  assert.equal(failures.length, 0, `LOST_REPLY_AFTER_APPLY_FAIL: ${failures.join(', ')}`);
  console.log(`LOST_REPLY_AFTER_APPLY_PASS: ${results.join(' ')}`);
}

async function testResendFocusedEditing(cdp) {
  // Type 330 + Tab -> Shift+Tab back, select all, type '3' -> initial 330 reply lost after apply:
  // automatic resend must NOT post half-typed '3' or overwrite focused field; typing '50' + Tab posts 350 once.
  const results = [];
  for (const kind of ['reset', '502']) {
    await openDemo(cdp, 'ventilated-disc-brake');
    await installAjaxProbe(cdp);
    const field0Id = await cdp.evalJS('document.querySelectorAll(\'#sc-controls-form input[type="number"]\')[0].id');
    let heldId = null;
    let pausedFirst = false;
    const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
      if (ev.request.url.includes('/gdlAjax') && !pausedFirst) {
        pausedFirst = true;
        heldId = ev.requestId;
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    });
    await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Response' }] });

    try {
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitFor(async () => ({ ok: Boolean(heldId) }), 'true', 10000, `${kind} 330 response paused`);

      // Shift+Tab back into field 0, select all, type '3' while 330 response is still pending
      await pressKey(cdp, 'Tab', 'Tab', 9, 8);
      const backActive = await cdp.evalJS('document.activeElement?.id || null');
      assert.equal(backActive, field0Id, `Shift+Tab expected focus on ${field0Id}, got ${backActive}`);
      await selectAndType(cdp, '3');

      if (kind === 'reset') {
        await cdp.send('Fetch.failRequest', { requestId: heldId, errorReason: 'ConnectionReset' }).catch(() => {});
      } else {
        await cdp.send('Fetch.fulfillRequest', {
          requestId: heldId,
          responseCode: 502,
          responseHeaders: [{ name: 'Content-Type', value: 'text/plain' }],
          body: Buffer.from('Bad Gateway').toString('base64'),
        }).catch(() => {});
      }
      await sleep(450);

      const mid = await readState(cdp, 0, 'disc_diameter');
      const midPosts = await cdp.evalJS('window.__scProbe.total');
      assert.equal(mid.activeId, field0Id, `${kind}: focus left field0 during dropped reply (${mid.activeId})`);
      assert.equal(mid.field, '3', `${kind}: focused field overwritten during edit (${mid.field})`);
      assert.equal(midPosts, 1, `${kind}: auto-resend fired while visitor was editing (${midPosts} posts)`);

      for (const ch of '50') {
        await cdp.send('Input.dispatchKeyEvent', { type: 'keyDown', text: ch, unmodifiedText: ch, key: ch });
        await cdp.send('Input.dispatchKeyEvent', { type: 'keyUp', key: ch });
      }
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitAjaxIdle(cdp, 20000);
      await cdp.send('Fetch.disable');
    } finally {
      offFetch();
      await cdp.send('Fetch.disable').catch(() => {});
    }

    const postsTotal = await cdp.evalJS('window.__scProbe.total');
    const pre = await readState(cdp, 0, 'disc_diameter');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 0, 'disc_diameter');
    assert.equal(postsTotal, 2, `${kind}: expected 1 initial (330) + 1 final (350) post, got ${postsTotal}`);
    assert.equal(Number(pre.field), 350, `${kind}: expected field=350, got ${pre.field}`);
    assert.equal(Number(pre.stlVal), 350, `${kind}: expected stl=350, got ${pre.stlVal}`);
    assert.equal(Number(rel.field), 350, `${kind}: expected reload field=350, got ${rel.field}`);
    assert.equal(Number(rel.stlVal), 350, `${kind}: expected reload stl=350, got ${rel.stlVal}`);
    results.push(`${kind}=${pre.field}/${pre.stlVal}/${rel.field}(${postsTotal}p)`);
  }
  console.log(`RESEND_FOCUSED_EDITING_PASS: ${results.join(' ')}`);
}

async function testLostPostUnfocused(cdp) {
  // Cases 4 & 5: Post lost BEFORE reaching server while focus already moved away; visitor never returns to field 0.
  const results = [];
  const failures = [];
  for (const mode of ['reset', 'timeout']) {
    await openDemo(cdp, 'ventilated-disc-brake');
    if (mode === 'timeout') await cdp.evalJS('window.__scInFlightTimeoutMs = 1200');
    let first = true;
    const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
      if (!ev.request.url.includes('/gdlAjax')) {
        await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
        return;
      }
      if (first) {
        first = false;
        if (mode === 'reset') {
          await cdp.send('Fetch.failRequest', { requestId: ev.requestId, errorReason: 'ConnectionReset' }).catch(() => {});
          return;
        }
        // Restore default timeout so only request #1 aborts at 1200 ms and the automatic resend has full timeout
        await cdp.evalJS('window.__scInFlightTimeoutMs = 120000').catch(() => {});
        return;
      }
      await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
    });
    await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Request' }] });

    try {
      await focusField(cdp, 0);
      await selectAndType(cdp, '330');
      await pressKey(cdp, 'Tab', 'Tab', 9);
      await waitAjaxIdle(cdp, 20000);
      await cdp.send('Fetch.disable');
    } finally {
      offFetch();
      await cdp.send('Fetch.disable').catch(() => {});
    }

    const pre = await readState(cdp, 0, 'disc_diameter');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 0, 'disc_diameter');
    if (Number(pre.field) !== 330 || Number(pre.stlVal) !== 330 || Number(rel.field) !== 330) {
      failures.push(`${mode}(field=${pre.field},stl=${pre.stlVal},reload=${rel.field})`);
    }
    results.push(`${mode}=${pre.field}/${pre.stlVal}/${rel.field}`);
  }
  assert.equal(failures.length, 0, `LOST_POST_UNFOCUSED_FAIL: ${failures.join(', ')}`);
  console.log(`LOST_POST_UNFOCUSED_PASS: ${results.join(' ')}`);
}

async function testEnterTabOnce(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  let heldId = null;
  let holdFirst = true;
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax') && holdFirst) {
      holdFirst = false;
      heldId = ev.requestId;
      return;
    }
    await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Request' }] });

  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '330');
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitFor(async () => ({ ok: Boolean(heldId) }), 'true', 5000, 'Enter post paused');
    // Press Tab while Enter's post is still in flight
    await pressKey(cdp, 'Tab', 'Tab', 9);
    await sleep(120);
    if (heldId) {
      await cdp.send('Fetch.continueRequest', { requestId: heldId }).catch(() => {});
      heldId = null;
    }
    await waitAjaxIdle(cdp, 15000);
    await cdp.send('Fetch.disable');
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const totalPosts = await cdp.evalJS('window.__scProbe.total');
  const pre = await readState(cdp, 0, 'disc_diameter');
  await reloadAndWait(cdp);
  const rel = await readState(cdp, 0, 'disc_diameter');
  assert.equal(totalPosts, 1, `Enter then Tab while busy expected 1 post, got ${totalPosts}`);
  assert.equal(Number(pre.stlVal), 330, `Enter+Tab STL expected 330, got ${pre.stlVal}`);
  assert.equal(Number(rel.field), 330, `Enter+Tab reload expected 330, got ${rel.field}`);
  console.log(`ENTER_TAB_ONCE_PASS: posts=${totalPosts} stl=${pre.stlVal} reload=${rel.field}`);
}

async function testSlowReplyNoAbort(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  const defaultMs = await cdp.evalJS('window.__scInFlightTimeoutMs');
  assert.ok(typeof defaultMs === 'number' && defaultMs >= 90000, `Expected default timeout >= 90000 ms, got ${defaultMs}`);
  await installAjaxProbe(cdp);
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax')) {
      // Hold past 45 s so the test distinguishes 120 s from the old 45 s abort
      await sleep(47000);
    }
    await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Response' }] });

  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '330');
    await pressKey(cdp, 'Tab', 'Tab', 9);
    await waitAjaxIdle(cdp, 65000);
    await cdp.send('Fetch.disable');
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const postsTotal = await cdp.evalJS('window.__scProbe.total');
  const pre = await readState(cdp, 0, 'disc_diameter');
  await reloadAndWait(cdp);
  const rel = await readState(cdp, 0, 'disc_diameter');
  assert.equal(postsTotal, 1, `Slow reply should complete in 1 post without aborting, got ${postsTotal}`);
  assert.equal(Number(pre.stlVal), 330, `Slow reply STL expected 330, got ${pre.stlVal}`);
  assert.equal(Number(rel.field), 330, `Slow reply reload expected 330, got ${rel.field}`);
  console.log(`SLOW_REPLY_NO_ABORT_PASS: holdMs=47000 timeoutMs=${defaultMs} posts=${postsTotal} reload=${rel.field}`);
}

async function testQueuedClickOffsets(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  const reqs = [];
  const offFetch = cdp.on('Fetch.requestPaused', async (ev) => {
    if (ev.request.url.includes('/gdlAjax')) {
      reqs.push({ id: ev.requestId, body: ev.request.postData || '' });
      if (reqs.length === 1) return; // hold first field request while Wireframe is clicked
    }
    await cdp.send('Fetch.continueRequest', { requestId: ev.requestId }).catch(() => {});
  });
  await cdp.send('Fetch.enable', { patterns: [{ urlPattern: '*/gdlAjax*', requestStage: 'Request' }] });

  try {
    await focusField(cdp, 0);
    await selectAndType(cdp, '330');
    await pressKey(cdp, 'Tab', 'Tab', 9);
    await waitFor(async () => ({ ok: reqs.length >= 1 }), 'true', 5000, 'field post paused');

    const wfCenter = await cdp.evalJS(`(() => {
      var s = Array.from(document.querySelectorAll('span')).find((e) => e.textContent.trim() === 'Wireframe');
      if (!s) return null;
      var r = s.getBoundingClientRect();
      return { x: r.left + r.width * 0.5, y: r.top + r.height * 0.5 };
    })()`);
    assert.ok(wfCenter, 'Expected Wireframe button');
    await cdp.send('Input.dispatchMouseEvent', { type: 'mousePressed', x: wfCenter.x, y: wfCenter.y, button: 'left', clickCount: 1 });
    await cdp.send('Input.dispatchMouseEvent', { type: 'mouseReleased', x: wfCenter.x, y: wfCenter.y, button: 'left', clickCount: 1 });
    await sleep(60);

    // Release first request; its reply replaces the Wireframe span, then queued Wireframe replays
    await cdp.send('Fetch.continueRequest', { requestId: reqs[0].id }).catch(() => {});
    await waitFor(async () => ({ ok: reqs.length >= 2 }), 'true', 10000, 'queued click request');
    await waitAjaxIdle(cdp, 15000);
    await cdp.send('Fetch.disable');
  } finally {
    offFetch();
    await cdp.send('Fetch.disable').catch(() => {});
  }

  const wfBody = reqs[1]?.body || '';
  assert.ok(/(?:^|&)x=-?[0-9]+(?:[.][0-9]+)?&y=-?[0-9]+(?:[.][0-9]+)?(?:&|$)/.test(wfBody), `Expected numeric x and y offsets in queued click POST body, got: ${wfBody}`);
  console.log(`QUEUED_CLICK_OFFSETS_PASS: body=${wfBody.slice(0, 140)}`);
}

async function testRapidTable(cdp) {
  // 1. Disc brake 5x ArrowUp across 12 timing gaps (0..400 ms)
  const gaps = [0, 0, 50, 50, 100, 150, 200, 250, 300, 350, 400, 0];
  let discWrong = 0;
  let maxInFlightSeen = 0;
  for (const gap of gaps) {
    await openDemo(cdp, 'ventilated-disc-brake');
    await installAjaxProbe(cdp);
    await focusField(cdp, 2);
    await selectAndType(cdp, '16');
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitAjaxIdle(cdp);
    await focusField(cdp, 2);
    for (let k = 0; k < 5; k++) {
      await pressKey(cdp, 'ArrowUp', 'ArrowUp', 38);
      if (gap > 0) await sleep(gap);
    }
    await waitAjaxIdle(cdp);
    const maxF = await cdp.evalJS('window.__scProbe.maxInFlight');
    if (maxF > maxInFlightSeen) maxInFlightSeen = maxF;
    const pre = await readState(cdp, 2, 'vane_count');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 2, 'vane_count');
    if (Number(pre.field) !== 26 || Number(pre.stlVal) !== 26 || Number(rel.field) !== 26 || pre.activeId !== pre.id) {
      discWrong++;
    }
  }
  assert.equal(maxInFlightSeen, 1, `Expected max 1 request in flight, saw ${maxInFlightSeen}`);
  assert.equal(discWrong, 0, `Disc 5x ArrowUp wrong=${discWrong}/12`);

  // 2. Spinner clicks 5x (3 runs)
  let spinnerWrong = 0;
  for (let r = 0; r < 3; r++) {
    await openDemo(cdp, 'ventilated-disc-brake');
    await installAjaxProbe(cdp);
    await focusField(cdp, 2);
    await selectAndType(cdp, '16');
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitAjaxIdle(cdp);
    const pt = await cdp.evalJS(`(() => {
      var el = document.querySelectorAll('#sc-controls-form input[type="number"]')[2];
      var b = el.getBoundingClientRect();
      return { x: b.right - 6, y: b.top + b.height * 0.28 };
    })()`);
    for (let k = 0; k < 5; k++) {
      await cdp.send('Input.dispatchMouseEvent', { type: 'mousePressed', x: pt.x, y: pt.y, button: 'left', clickCount: 1 });
      await cdp.send('Input.dispatchMouseEvent', { type: 'mouseReleased', x: pt.x, y: pt.y, button: 'left', clickCount: 1 });
      await sleep(50);
    }
    await waitAjaxIdle(cdp);
    const pre = await readState(cdp, 2, 'vane_count');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 2, 'vane_count');
    if (Number(pre.field) !== 26 || Number(rel.field) !== 26 || Number(pre.stlVal) !== 26) spinnerWrong++;
  }
  assert.equal(spinnerWrong, 0, `Spinner 5x wrong=${spinnerWrong}/3`);

  // 3. Temple 3x ArrowUp (3 runs)
  let templeWrong = 0;
  for (let r = 0; r < 3; r++) {
    await openDemo(cdp, 'devotional-sanctuary');
    await installAjaxProbe(cdp);
    await focusField(cdp, 5);
    await selectAndType(cdp, '24');
    await pressKey(cdp, 'Enter', 'Enter', 13);
    await waitAjaxIdle(cdp);
    await focusField(cdp, 5);
    for (let k = 0; k < 3; k++) {
      await pressKey(cdp, 'ArrowUp', 'ArrowUp', 38);
      await sleep(120);
    }
    await waitAjaxIdle(cdp);
    const pre = await readState(cdp, 5, 'amalaka_ribs');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 5, 'amalaka_ribs');
    if (Number(pre.field) !== 30 || Number(rel.field) !== 30 || Number(pre.stlVal) !== 30) templeWrong++;
  }
  assert.equal(templeWrong, 0, `Temple 3x ArrowUp wrong=${templeWrong}/3`);

  // 4. Enter 3x (320 -> 330 -> 340, 4 runs)
  let enterWrong = 0;
  for (let r = 0; r < 4; r++) {
    await openDemo(cdp, 'ventilated-disc-brake');
    await installAjaxProbe(cdp);
    for (const v of ['320', '330', '340']) {
      await focusField(cdp, 0);
      await selectAndType(cdp, v);
      await pressKey(cdp, 'Enter', 'Enter', 13);
      await sleep(80);
    }
    await waitAjaxIdle(cdp);
    const pre = await readState(cdp, 0, 'disc_diameter');
    await reloadAndWait(cdp);
    const rel = await readState(cdp, 0, 'disc_diameter');
    if (Number(pre.field) !== 340 || Number(rel.field) !== 340 || Number(pre.stlVal) !== 340 || pre.activeId !== pre.id) {
      enterWrong++;
    }
  }
  assert.equal(enterWrong, 0, `Enter 3x wrong=${enterWrong}/4`);
  console.log(`RAPID_TABLE_PASS: maxInFlight=${maxInFlightSeen} disc=${discWrong}/12 spinner=${spinnerWrong}/3 temple=${templeWrong}/3 enter3x=${enterWrong}/4`);
}

async function testFocusAndSync(cdp) {
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  // Concurrent typing focus preservation: 9999 -> Tab -> Shift+Tab back -> type 9 (kept visible across 9999 reply)
  await focusField(cdp, 0);
  await selectAndType(cdp, '9999');
  await pressKey(cdp, 'Tab', 'Tab', 9);
  await pressKey(cdp, 'Tab', 'Tab', 9, 8); // Shift+Tab
  await selectAndType(cdp, '9');
  await waitAjaxIdle(cdp);
  const mid = await readState(cdp, 0, 'disc_diameter');
  assert.equal(mid.field, '9', `Concurrent typed value lost on clamp reply: ${mid.field}`);
  assert.equal(mid.activeId, mid.id, 'Focus lost on concurrent clamp reply');
  // Untouched Enter on a settled field sends 0 extra posts
  await openDemo(cdp, 'ventilated-disc-brake');
  await installAjaxProbe(cdp);
  await focusField(cdp, 0);
  await pressKey(cdp, 'Enter', 'Enter', 13);
  await sleep(120);
  const untouchedPosts = await cdp.evalJS('window.__scProbe.total');
  assert.equal(untouchedPosts, 0, `Untouched Enter sent ${untouchedPosts} posts`);

  // View <select> keeps focus across reply
  const selRes = await cdp.evalJS(`(() => {
    var sel = document.querySelector('select[name*="VIEW"]') || Array.from(document.querySelectorAll('select')).find((s) => s.id && s.id !== 'sc-switcher');
    if (!sel || sel.options.length < 2) return { skip: true };
    sel.focus();
    sel.selectedIndex = (sel.selectedIndex + 1) % sel.options.length;
    sel.dispatchEvent(new Event('change', { bubbles: true }));
    return { id: sel.id, active: document.activeElement?.id };
  })()`);
  await waitAjaxIdle(cdp);
  const selAfter = await cdp.evalJS('document.activeElement?.id || null');
  if (!selRes.skip) {
    assert.equal(selAfter, selRes.id, `View select lost focus: expected ${selRes.id}, got ${selAfter}`);
  }
  console.log(`FOCUS_SYNC_PASS: concurrent=${mid.field} untouchedEnter=${untouchedPosts} viewSelect=${selRes.skip ? 'skip' : selAfter}`);
}

async function testWireframeConsole(cdp) {
  const report = [];
  for (const slug of ALL_SLUGS) {
    cdp.consoleErrors.length = 0;
    cdp.failedRequests.length = 0;
    await openDemo(cdp, slug);
    const hasWf = await cdp.evalJS(`(() => {
      var spans = Array.from(document.querySelectorAll('span')).filter((s) => s.textContent.trim() === 'Wireframe');
      if (!spans.length) return false;
      spans[0].click();
      return true;
    })()`);
    assert.equal(hasWf, true, `Wireframe toggle not found on ${slug}`);
    await waitAjaxIdle(cdp);
    await sleep(250);
    const hasSh = await cdp.evalJS(`(() => {
      var spans = Array.from(document.querySelectorAll('span')).filter((s) => s.textContent.trim() === 'Shaded');
      if (!spans.length) return false;
      spans[0].click();
      return true;
    })()`);
    assert.equal(hasSh, true, `Shaded toggle not found on ${slug}`);
    await waitAjaxIdle(cdp);
    await sleep(300);
    assert.equal(cdp.failedRequests.length, 0, `${slug} failed requests: ${JSON.stringify(cdp.failedRequests)}`);
    report.push({ slug, consoleErrors: [...cdp.consoleErrors] });
  }
  const errDemos = report.filter((r) => r.consoleErrors.length > 0);
  console.log(`WIREFRAME_CONSOLE_REPORT (diagnostic report only; non-failing): total=${report.length} errorDemos=${errDemos.length} details=${JSON.stringify(errDemos)}`);
}

const profile = `/tmp/showcase-browser-test-${process.pid}`;
const chrome = spawn(findChromium(), [
  '--headless=new', '--no-sandbox', '--enable-webgl',
  '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader',
  '--hide-scrollbars', '--remote-debugging-port=0', '--window-size=1440,900',
  '--disk-cache-dir=/dev/null', `--user-data-dir=${profile}`, 'about:blank',
], { stdio: 'ignore' });

let cdp = null;
try {
  const port = await waitPort(profile);
  let targets = [];
  for (let i = 0; i < 50; i++) {
    try {
      targets = await (await fetch(`http://127.0.0.1:${port}/json`)).json();
      if (targets.length) break;
    } catch {}
    await sleep(150);
  }
  assert.ok(targets.length > 0, 'Expected Chromium page target');
  cdp = await connectCdp(targets[0].webSocketDebuggerUrl);
  await cdp.send('Emulation.setDeviceMetricsOverride', { width: 1440, height: 900, deviceScaleFactor: 1, mobile: false });

  if (want('enter-retype')) await testEnterRetype(cdp);
  if (want('reload-midflight')) await testReloadMidflight(cdp);
  if (want('inflight-timeout')) await testInflightTimeout(cdp);
  if (want('lost-post')) await testLostPostResend(cdp);
  if (want('lost-reply-after-apply')) await testLostReplyAfterApply(cdp);
  if (want('resend-focused-editing')) await testResendFocusedEditing(cdp);
  if (want('lost-post-unfocused')) await testLostPostUnfocused(cdp);
  if (want('enter-tab-once')) await testEnterTabOnce(cdp);
  if (want('slow-reply-no-abort')) await testSlowReplyNoAbort(cdp);
  if (want('queued-click-offsets')) await testQueuedClickOffsets(cdp);
  if (want('rapid-table')) await testRapidTable(cdp);
  if (want('focus-sync')) await testFocusAndSync(cdp);
  if (want('wireframe-console')) await testWireframeConsole(cdp);

  console.log('SHOWCASE_BROWSER_TEST_ALL_OK=1');
} finally {
  try { cdp?.ws?.close(); } catch {}
  try { chrome.kill('SIGKILL'); } catch {}
  await fs.rm(profile, { recursive: true, force: true }).catch(() => {});
}
