// Pictures of chapter 07: the first reading without and with the second page, and what the new field of the service brings.
import http from 'node:http';
import { see, snap, world } from '../e2e/world.mjs';
import { readAll } from '../server/jobs/sync.ts';

/** The first card of the page with this text and a little of the ground around it, or only its left part. */
async function card(page, text, left) {
  const { x, y, width, height } = await page.locator('.card').filter({ hasText: text }).first().boundingBox();
  return { clip: { x: x - 10, y: y - 10, width: left ?? width + 20, height: height + 20 } };
}
const narrow = (page, width = 1060) => page.setViewportSize({ width, height: 1200 });

/** Hands every question on to the simulated SAP and takes __next out of the answer: AMS sees what a program sees that
 *  does not look for it. */
const withoutNext = target => new Promise(ok => {
  const server = http.createServer(async (req, res) => {
    const answer = await fetch(target + req.url, { headers: { authorization: req.headers.authorization, accept: 'application/json' } });
    const text = (await answer.text()).replace(/,"__next":"[^"]*"/, '');
    res.writeHead(answer.status, { 'content-type': answer.headers.get('content-type') }).end(text);
  }).listen(0, '127.0.0.1', () => ok({ url: `http://127.0.0.1:${server.address().port}`, stop: () => server.close() }));
});
/** The administrator reads the whole company on the first day, with the program that stops at the first page. */
async function firstPageOnly({ db, at }) {
  const sap = process.env.SAP_URL, cut = await withoutNext(sap);
  process.env.SAP_URL = cut.url;
  at('2027-01-11 08:00');
  await readAll(db);
  process.env.SAP_URL = sap;
  cut.stop();
}

const half = await world('golive', { play: firstPageOnly });
const admin = await half.open('ams.admin', '/sap/sync', { device: 'pc' });
await narrow(admin);
await see(admin, 'ทะเบียนทั้งบริษัท');
await snap(admin, 'half', await card(admin, 'สิ่งที่อ่าน', 740));
const lost = await half.open('office.keeper', '/items/M-000045');
await see(lost, 'ยังไม่ได้อ่านจาก SAP');
await snap(lost, 'lost', await card(lost, 'สถานะทางบัญชี'));
await half.stop();

// the next morning the program follows __next
const whole = await world('golive', { play: async p => { await firstPageOnly(p); await p.morning(p.db, '2027-01-12'); } });
const runs = await whole.open('ams.admin', '/sap/sync', { device: 'pc' });
await narrow(runs);
await see(runs, '12.01.2027 05:00');
await snap(runs, 'first', await card(runs, 'สิ่งที่อ่าน', 740));
await whole.stop();

const w = await world('january');
const item = await w.open('office.keeper', '/items/M-000045');
await narrow(item, 390);
await see(item, 'อ่านจาก SAP เมื่อ');
await snap(item, 'holder', await card(item, 'สำเนาจาก SAP'));
await w.stop();
