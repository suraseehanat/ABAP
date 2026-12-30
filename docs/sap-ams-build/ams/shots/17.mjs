// Pictures of chapter 17: a hall without a signal, the same page after a reload, a login that is over, a wrong clock,
// and an area that waits for the phone of a colleague.
import { createRequire } from 'node:module';
import { labelHtml } from '../e2e/label.mjs';
import { see, snap, tap, world } from '../e2e/world.mjs';

const NO = 'CR-2027-01';
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
/** A part of the phone, from this height on. */
const part = (y, height) => ({ clip: { x: 0, y, width: 390, height } });

// the labels of the painting area, and a camera that shows the one the counter holds
const { chromium } = createRequire(import.meta.url)('playwright');
const maker = await chromium.launch(), drawing = await maker.newPage({ viewport: { width: 700, height: 360 } }), LABEL = {};
for (const [tag, name] of [['TC-MC-0020', 'ห้องพ่นสี'], ['TC-MC-0021', 'เตาอบสี']]) {
  await drawing.setContent(`<body style="margin:0">${await labelHtml(`https://tag.example.com/${tag}`, tag, name, { mm: 11 })}</body>`);
  LABEL[tag] = 'data:image/png;base64,' + (await drawing.locator('div').first().screenshot()).toString('base64');
}
await maker.close();
const camera = () => {
  const canvas = Object.assign(document.createElement('canvas'), { width: 1280, height: 960 }), x = canvas.getContext('2d');
  let label;
  setInterval(() => {
    const wall = x.createLinearGradient(0, 0, 500, 960);
    wall.addColorStop(0, '#7d8a94'); wall.addColorStop(1, '#46515a');
    x.fillStyle = wall; x.fillRect(0, 0, 1280, 960);
    if (label) x.drawImage(label, 310, 315, 660, 330);
  }, 80);
  window.hold = async png => { const i = Object.assign(new Image(), { src: png }); await i.decode(); label = i; };
  navigator.mediaDevices.getUserMedia = async () => canvas.captureStream(12);
};
const scan = async (page, tag, name) => { await page.evaluate(png => window.hold(png), LABEL[tag]); await see(page, name); };

// 25.11.2027 14:00: the list is loaded at the door, the hall has no signal
const w = await world('counting', { play: async p => { p.at('2027-11-25 14:00'); } });
const phone = (user, options = {}) => w.open(user, '/count', { scripts: [camera], ...options });
const a = await phone('count.a');
await see(a, 'รายการในโทรศัพท์ 61 ชิ้น');
await tap(a, 'PAINT');
await see(a, 'เลือกห้องที่จะนับ');
await a.context().setOffline(true);
await tap(a, 'PT-01');
await scan(a, 'TC-MC-0020', 'ห้องพ่นสี');
await scan(a, 'TC-MC-0021', 'เตาอบสี');
await see(a, 'เก็บไว้ในโทรศัพท์ 2 รายการ');
await snap(a, 'hall', part(0, 552));
await a.goto(`${w.url}/count`);
await see(a, 'ต่อระบบไม่ได้');
await snap(a, 'reload', part(0, 508));

// the login ends while the lines wait
await a.context().clearCookies();
await a.context().setOffline(false);
await see(a, 'หมดเวลาล็อกอินแล้ว');
await see(a, 'จะส่งเองเมื่อล็อกอินใหม่');
await snap(a, 'login', part(0, 270));
await button(a, 'ล็อกอิน');
await a.locator('#p input').fill('demo');
await button(a, 'เข้าสู่ระบบ');
await a.getByText('เก็บไว้ในโทรศัพท์').first().waitFor({ state: 'hidden' });

// a clock that is wrong by 47 minutes
const c = await phone('count.a', { clock: 47 * 60_000 });
await see(c, 'นาฬิกาโทรศัพท์ต่างจากระบบ 47 นาที');
await snap(c, 'clock', part(0, 270));

await w.stop();

// the end of the area: a colleague is still at work in it, and nobody has heard from him
const end = async page => { await button(page, 'จบพื้นที่ PAINT'); await see(page, 'หลังจบพื้นที่ คนที่นับไปแล้ว'); };
for (const [name, enters, text, height] of [['wait', true, 'ส่วนของคุณจบแล้ว', 232], ['unheard', false, 'ยังไม่เคยได้รับข้อมูล', 286]]) {
  const r = await world('painting');
  if (enters) {
    const b = await r.open('count.b', `/count/${NO}/PAINT`);
    await tap(b, 'PT-01');
    await see(b, 'ให้ QR อยู่ในกรอบ');
    await b.waitForTimeout(600);
  }
  const p = await r.open('count.a', `/count/${NO}/PAINT`);
  await see(p, 'เลือกห้องที่จะนับ');
  await end(p);
  await button(p, 'จบพื้นที่');
  await see(p, text);
  await p.waitForTimeout(300);
  await snap(p, name, part(48, height));
  await r.stop();
}
