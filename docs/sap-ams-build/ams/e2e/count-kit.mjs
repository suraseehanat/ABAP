// A round that is being counted, phones with a camera that shows the label the test holds, and a network that can misbehave.
import assert from 'node:assert/strict';
import http from 'node:http';
import { createRequire } from 'node:module';
import { labelHtml } from './label.mjs';
import { see, tap, world } from './world.mjs';

const { chromium } = createRequire(import.meta.url)('playwright');
export const NO = 'CR-2027-01';
export const START = Date.parse('2027-01-11T08:00:00+07:00');
export const AREAS = [
  { location: 'WELD', counters: ['count.a', 'count.b'] },
  { location: 'PRESS', counters: ['count.b', 'count.c'] },
  { location: 'PAINT', counters: ['count.a', 'count.c'] },
  { location: 'OFFICE', counters: ['count.a', 'count.b', 'count.c'] },
];
export const wait = ms => new Promise(ok => setTimeout(ok, ms));

// ---------- the labels, drawn once
const NAMES = {
  'TC-MC-0005': 'ชุดเชื่อม MIG', 'TC-MC-0012': 'เครื่องเชื่อมจุด',
  'TC-MC-0007': 'เครื่องอัดไฮดรอลิก', 'TC-MC-0013': 'เครื่องเจียร',
};
const maker = await chromium.launch();
const drawing = await maker.newPage({ viewport: { width: 700, height: 360 } });
const PICTURE = {};
for (const [tag, name] of Object.entries(NAMES)) {
  await drawing.setContent(
    `<body style="margin:0">${await labelHtml(`https://tag.example.com/${tag}`, tag, name, { mm: 11 })}</body>`);
  PICTURE[tag] = 'data:image/png;base64,' + (await drawing.locator('div').first().screenshot()).toString('base64');
}
await maker.close();
export const photo = Buffer.from(PICTURE['TC-MC-0005'].split(',')[1], 'base64');

// ---------- the phone
const camera = () => {
  const canvas = Object.assign(document.createElement('canvas'), { width: 1280, height: 960 });
  const x = canvas.getContext('2d');
  let label;
  setInterval(() => {
    x.fillStyle = '#5d6a75';
    x.fillRect(0, 0, 1280, 960);
    if (label) x.drawImage(label, 310, 315, 660, 330);
  }, 80);
  window.hold = async png => {
    const next = png && Object.assign(new Image(), { src: png });
    await next?.decode();
    label = next;
  };
  navigator.mediaDevices.getUserMedia = async () => canvas.captureStream(12);
};
/** Holds a label in front of the camera, or takes it away. */
export const hold = (page, tag) => page.evaluate(png => window.hold(png), PICTURE[tag] ?? null);

/** A phone of a counter with that camera. clock: how many milliseconds it is wrong. init: runs before the page. */
export const phone = (w, user, path, { init, ...options } = {}) =>
  w.open(user, path, { ...options, scripts: [camera, init].filter(Boolean), at: w.front });
export const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
/** Takes a picture with the camera button of an open dialog or card. */
export const shoot = page =>
  page.locator('input[type=file][capture]').last().setInputFiles({ name: 'photo.png', mimeType: 'image/png', buffer: photo });
/** Once the page says that the list is on the phone, the network may go away at any moment. */
export async function enter(page, area = 'WELD', room) {
  await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
  await tap(page, area);
  await see(page, 'เลือกห้องที่จะนับ');
  if (room) { await tap(page, room); await see(page, `${area} / ${room}`); }
}
export async function login(page, user) {
  await page.locator('#u input').fill(user);
  await page.locator('#p input').fill('demo');
  await button(page, 'เข้าสู่ระบบ');
}
export async function logout(page) {
  await page.locator('#me').click();
  await button(page, 'ออกจากระบบ');
  await see(page, 'เข้าสู่ระบบ');
}
/** What a phone does by itself when it runs short of space. After it only the copy that AMS has made is left. */
export const emptyCache = async page =>
  (await page.context().newCDPSession(page)).send('Network.clearBrowserCache');
export const words = page => page.evaluate(() => document.querySelector('#root').innerText.replace(/\s+/g, ' '));
/** What lies in one store of the phone. */
export const stored = (page, store) => page.evaluate(name => new Promise((ok, no) => {
  const open = indexedDB.open('ams-count');
  open.onerror = () => no(open.error);
  open.onsuccess = () => {
    const all = open.result.transaction(name).objectStore(name).getAll();
    all.onsuccess = () => { open.result.close(); ok(all.result); };
  };
}), store);

// ---------- the round, and the way to the server
/** A round that has just been started. env: for the server, for example another folder with the built app. */
export async function counting(env = {}) {
  const w = await world('golive', { sap: false, env });
  w.began = Date.now();
  const acc = await w.as('acc.asset');
  assert.deepEqual((await acc.post('/rounds', { plant: '1000', areas: AREAS })).body, { roundNo: NO });
  assert.equal((await acc.post(`/rounds/${NO}/start`)).status, 200);
  const things = async () => (await acc.get(`/rounds/${NO}/lines`)).body;
  return Object.assign(w, {
    acc, things, front: w.url,
    round: async () => (await acc.get(`/rounds/${NO}`)).body,
    linesOf: async tag => (await things()).find(t => t.tagNo === tag)?.lines ?? [],
  });
}
/** The same with a web server in front that can misbehave: w.rule = request => ({ status }) answers instead of AMS,
 *  ({ hold: () => promise }) keeps the answer of AMS back until the promise says so. */
export async function behindProxy(env) {
  const w = await counting(env), { port } = new URL(w.url), stop = w.stop;
  w.rule = () => ({});
  const proxy = http.createServer(async (q, s) => {
    const { status, hold } = w.rule(q) ?? {};
    if (status) { q.resume(); return s.writeHead(status, { 'content-type': 'text/html' }).end(`<h1>${status}</h1>`); }
    const call = { host: 'localhost', port, path: q.url, method: q.method, headers: q.headers };
    const way = http.request(call, async a => {
      await hold?.();
      s.writeHead(a.statusCode, a.headers);
      a.pipe(s);
    });
    way.on('error', () => s.destroy());
    q.pipe(way);
  });
  await new Promise(ok => proxy.listen(0, ok));
  w.front = `http://localhost:${proxy.address().port}`;
  w.stop = async () => { await stop(); proxy.closeAllConnections(); proxy.close(); };
  return w;
}
