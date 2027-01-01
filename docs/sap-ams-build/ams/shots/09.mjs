// Chapter 09: message 3 on the afternoon of 15.02.2027, and what is left to do when SAP says done but has another value.
import { see, snap, world } from '../e2e/world.mjs';

const MACHINE = { asset: '200012-0' };
const locked = async p => {
  await p.sim('lock', { ...MACHINE, user: 'AAUSER01' });
  await p.round(p.db, '2027-02-15 15:15');
};
const lost = async p => {
  await locked(p);
  await p.sim('unlock', MACHINE);
  await p.sim('lose-answer');
  await p.round(p.db, '2027-02-15 15:30');
};
/** After the lost answer an accountant puts the old room back, then the same message comes again. */
const corrected = async p => {
  await lost(p);
  await p.sim('change', { ...MACHINE, from: '2027-02-15', fields: { room: 'W-01' } });
  await p.round(p.db, '2027-02-15 15:45');
};

/** The upper part of the page, without the bar at its end. */
const part = async (page, name, height) => {
  await page.setViewportSize({ width: 390, height: height + 90 });
  await snap(page, name, { clip: { x: 0, y: 0, width: 390, height } });
};

async function message(name, scene, play, text, height = 660) {
  const w = await world(scene, { play }), p = await w.open('ams.admin', '/sap/outbox/3');
  await see(p, text);
  await see(p, 'ใน SAP ตอนนี้');
  await part(p, name, height);
  return w;
}
await (await message('locked', 'moved', locked, 'AAUSER01')).stop();
await (await message('no-answer', 'moved', lost, 'SAP ไม่ตอบ')).stop();
await (await message('sent', 'sent', undefined, 'ส่งไป 3 ครั้ง')).stop();

const w = await message('corrected', 'moved', corrected, 'ส่งไป 3 ครั้ง', 590);
const p = await w.open('weld.keeper', '/conflicts');
await p.getByText('ที่ตั้งของเครื่องเชื่อมจุด 35 kVA').click();
await see(p, 'ไปดูของแล้วเลือก');
await part(p, 'conflict', 590);
await w.stop();
process.exit(0);
