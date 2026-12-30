// Scans the label with a simulated camera, on a phone-sized screen, against the simulated SAP.
//   node e2e/scan.mjs [folder for pictures]
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { mkdirSync, mkdtempSync } from 'node:fs';
import { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { cameraVideo, labelHtml } from './label.mjs';

const { chromium, devices } = createRequire(import.meta.url)('playwright');
const shots = process.argv[2], tmp = mkdtempSync(join(tmpdir(), 'ams-'));
if (shots) mkdirSync(shots, { recursive: true });
const root = join(import.meta.dirname, '..');
const LINK = 'https://tag.example.com/TC-MC-0012';

const start = (args, env, ready) => new Promise((ok, no) => {
  const p = spawn('node', args, { cwd: root, env: { ...process.env, ...env } });
  p.stdout.on('data', d => String(d).includes(ready) && ok(p));
  p.stderr.on('data', d => process.stderr.write(d));
  p.on('exit', c => no(new Error(`${args[0]} ended with ${c}`)));
});
let n = 0;
async function world({ sapDown, classes } = {}) {   // own ports for each test, so that they can run side by side
  const sap = 8100 + 2 * n, ams = 8101 + 2 * n++;
  const ps = [await start(['server/index.ts'], { PORT: ams, SAP_URL: `http://localhost:${sap}`, AMS_NOW: '2027-02-16T09:12:00+07:00' }, 'AMS on')];
  if (!sapDown) ps.push(await start(['mock-sap/server.mjs'], { SAP_PORT: sap, ...(classes && { SAP_CLASSES: classes }) }, 'simulated SAP'));
  return { url: `http://localhost:${ams}`, stop: () => ps.forEach(p => { p.removeAllListeners('exit'); p.kill(); }) };
}
async function phone(video, { camera = true } = {}) {
  const browser = await chromium.launch({ args: ['--use-fake-device-for-media-stream', '--use-fake-ui-for-media-stream', ...(video ? [`--use-file-for-fake-video-capture=${video}`] : [])] });
  const page = await (await browser.newContext({ ...devices['iPhone 13'], defaultBrowserType: undefined, locale: 'th-TH' })).newPage();
  if (!camera) await page.addInitScript(() => {   // what a phone answers after the user taps "Don't allow"
    navigator.mediaDevices.getUserMedia = async () => { throw new DOMException('Permission denied', 'NotAllowedError'); };
  });
  else await page.addInitScript(() => {
    const real = navigator.mediaDevices?.getUserMedia?.bind(navigator.mediaDevices); if (!real) return;
    window.tracks = [];
    navigator.mediaDevices.getUserMedia = async c => { const s = await real(c); window.tracks.push(...s.getTracks()); return s; };
  });
  return { browser, page };
}
const snap = (page, name) => shots && page.screenshot({ path: join(shots, name + '.png') });
const see = (page, t) => page.getByText(t, { exact: false }).first().waitFor({ timeout: 8000 });

const maker = await chromium.launch();
if (shots) {   // the label itself, for the reader to scan from the page
  const p = await maker.newPage({ viewport: { width: 640, height: 340 }, deviceScaleFactor: 2 });
  await p.setContent(`<body style="margin:20px;background:#fff"><div style="width:600px;outline:1px solid #888">${await labelHtml(LINK, 'TC-MC-0012', 'เครื่องเชื่อมจุด', { mm: 10 })}</div></body>`);
  await p.locator('div').first().screenshot({ path: join(shots, 'label.png') }); await p.close();
}
const video = {};
for (const [k, link, o] of [['good', LINK, {}], ['dirty', LINK, { smear: true }], ['blur', LINK, { blur: 5 }], ['foreign', 'https://evil.example.net/login', {}]])
  await cameraVideo(maker, video[k] = join(tmp, k + '.y4m'), link, 'TC-MC-0012', 'เครื่องเชื่อมจุด', o);
await maker.close();

const tests = {
  async 'scan the label, see the machine, read SAP again'() {
    const w = await world(), { browser, page } = await phone(video.good);
    try {
      await page.goto(w.url); await see(page, 'ป้ายอยู่ตรงหน้าไหม'); await page.evaluate(() => document.fonts.ready); await snap(page, 'start');
      const t0 = Date.now();
      await page.getByText('สแกนป้าย').last().click();
      if (shots) { await page.locator('ui5-barcode-scanner-dialog').evaluate(d => new Promise(r => { const i = setInterval(() => d.isReadyToScan && (clearInterval(i), r()), 20); })); await snap(page, 'camera'); }
      await see(page, 'เครื่องเชื่อมจุด 35 kVA'); const ms = Date.now() - t0;
      await see(page, '16.02.2027 05:00'); await page.waitForTimeout(300); await snap(page, 'machine');
      const live = await page.evaluate(() => window.tracks.filter(t => t.readyState === 'live').length);
      assert.equal(live, 0, 'the camera is off after the scan');
      await page.getByText('อ่านใหม่').click(); await see(page, '16.02.2027 09:12'); await see(page, 'WELD / W-02');
      return `${ms} ms from tap to page`;
    } finally { await browser.close(); w.stop(); }
  },
  async 'a foreign QR code is refused and not opened'() {
    const w = await world(), { browser, page } = await phone(video.foreign);
    try { await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'QR นี้ไม่ใช่ป้ายของบริษัท'); assert.ok(page.url().startsWith(w.url)); }
    finally { await browser.close(); w.stop(); }
  },
  async 'a dirty label still scans'() {
    const w = await world(), { browser, page } = await phone(video.dirty);
    try { await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'เครื่องเชื่อมจุด 35 kVA'); }
    finally { await browser.close(); w.stop(); }
  },
  async 'a blurred picture does not count as a broken camera'() {
    const w = await world(), { browser, page } = await phone(video.blur);
    try {
      await page.goto(w.url); await page.evaluate(() => { window.errors = []; document.addEventListener('ui5-scan-error', e => window.errors.push(e.detail.message), true); document.addEventListener('scan-error', e => window.errors.push(e.detail.message), true); });
      await page.getByText('สแกนป้าย').last().click(); await page.waitForTimeout(3000);
      assert.equal(await page.getByText('เปิดกล้องไม่ได้').count(), 0);
      return 'scan-error events: ' + JSON.stringify([...new Set(await page.evaluate(() => window.errors))]);
    } finally { await browser.close(); w.stop(); }
  },
  async 'no camera permission: type the number instead'() {
    const w = await world(), { browser, page } = await phone(null, { camera: false });
    try {
      await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'ยังไม่ได้อนุญาตให้ใช้กล้อง'); await snap(page, 'denied');
      await page.locator('ui5-input input').fill('tc-mc-0014'); await page.getByText('เปิด', { exact: true }).click(); await see(page, 'เครื่องอัดลม 15 kW');
    } finally { await browser.close(); w.stop(); }
  },
  async 'SAP is down: the page still opens and keeps the old time'() {
    const w = await world({ sapDown: true }), { browser, page } = await phone(video.good);
    try { await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'เครื่องเชื่อมจุด 35 kVA'); await page.getByText('อ่านใหม่').click(); await see(page, 'SAP ไม่ตอบ'); await see(page, '16.02.2027 05:00'); await snap(page, 'sapdown'); }
    finally { await browser.close(); w.stop(); }
  },
  async 'a late answer from SAP does not bring back the previous machine'() {
    const w = await world(), { browser, page } = await phone(video.good);
    try {
      await page.route('**/refresh', async r => { await new Promise(ok => setTimeout(ok, 1500)); await r.continue(); });
      await page.goto(w.url + '/TC-MC-0012'); await see(page, 'เครื่องเชื่อมจุด 35 kVA');   // the link on the label opens the page
      await page.getByText('อ่านใหม่').click(); await page.getByText('สแกนชิ้นถัดไป').click();
      await page.locator('ui5-input input').fill('TC-MC-0014'); await page.getByText('เปิด', { exact: true }).click(); await see(page, 'เครื่องอัดลม 15 kW');
      await page.waitForTimeout(2000);
      assert.equal(await page.getByText('เครื่องเชื่อมจุด 35 kVA').count(), 0);
    } finally { await browser.close(); w.stop(); }
  },
  async 'a slow network: the button waits and the camera stays off'() {
    const w = await world(), { browser, page } = await phone(video.good);
    try {
      await page.route('**/api/tags/*', async r => { await new Promise(ok => setTimeout(ok, 1500)); await r.continue(); });
      await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'กำลังเปิด'); await see(page, 'เครื่องเชื่อมจุด 35 kVA');
      assert.equal(await page.evaluate(() => window.tracks.filter(t => t.readyState === 'live').length), 0);
    } finally { await browser.close(); w.stop(); }
  },
  async 'odd requests do not stop the server'() {
    const w = await world(), { browser } = await phone(null);
    try {
      const codes = [];
      for (const path of ['/%', '/api/tags/%E0%A4', '//', '/..%2fpackage.json', '/api/tags/TC-MC-0012']) codes.push((await fetch(w.url + path)).status);
      assert.deepEqual(codes, [400, 400, 200, 404, 200]);
    } finally { await browser.close(); w.stop(); }
  },
  async 'no authorization in SAP: say who can help'() {
    const w = await world({ classes: '00003200' }), { browser, page } = await phone(video.good);
    try { await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'เครื่องเชื่อมจุด 35 kVA'); await page.getByText('อ่านใหม่').click(); await see(page, 'AMS ไม่มีสิทธิ์อ่านทะเบียนนี้'); }
    finally { await browser.close(); w.stop(); }
  },
  async 'the prototype of the opening story: room in SAP differs'() {
    const w = await world(), { browser, page } = await phone(video.good);
    try {
      await page.route('**/api/tags/*', async r => { const x = await r.fetch(), b = await x.json(); b.sap.room = 'W-01'; await r.fulfill({ response: x, json: b }); });
      await page.goto(w.url); await page.getByText('สแกนป้าย').last().click(); await see(page, 'ที่ตั้งไม่ตรงกับ SAP'); await page.waitForTimeout(300); await snap(page, 'prototype');
    } finally { await browser.close(); w.stop(); }
  },
};

const only = process.env.ONLY, results = await Promise.all(Object.entries(tests).filter(([t]) => !only || t.includes(only)).map(async ([t, f]) => {
  try { return [true, t, await f()]; } catch (e) { return [false, t, e.message.split('\n')[0]]; }
}));
for (const [ok, t, note] of results) console.log(ok ? 'ok  ' : 'FAIL', t, note ? `(${note})` : '');
process.exit(results.every(r => r[0]) ? 0 : 1);
