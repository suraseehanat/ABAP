// Pictures of the opening chapter: what the reader does in the ten minute tour. The compressor that was
// counted in the wrong hall goes through the hands of three people, and the queue brings it to SAP.
import { see, snap, world } from '../e2e/world.mjs';
import { approve, confirm } from '../server/requests.ts';

const MOVE = 'RQ-2027-0057';
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
/** A card on the first page. The menu has entries with the same names. */
const todo = (page, title) => page.locator('.todo', { hasText: title }).click();

// ---------- 29.11.2027 08:30: three people, one request
let w = await world('followup');
const head = await w.open('prod.head');
await see(head, 'อนุมัติคำขอ');
await snap(head, 'home', { clip: { x: 0, y: 0, width: 390, height: 260 } });
await todo(head, 'อนุมัติคำขอ');
await head.getByText('เครื่องอัดลม 15 kW').first().click();
await see(head, 'รู้จากการตรวจนับ');
await button(head, 'อนุมัติ');
await see(head, 'รอยืนยันรับจากผู้ดูแลพื้นที่พ่นสี');

const keeper = await w.open('paint.keeper');
await todo(keeper, 'รับมอบของ');
await see(keeper, 'รอคุณรับ 1 คำขอ');
const tag = keeper.locator('ui5-input input').last();
await tag.fill('TC-MC-0014');
await tag.press('Enter');
await see(keeper, 'ตรวจป้ายแล้ว');
await snap(keeper, 'receive');
await button(keeper, 'ยืนยันรับของ');
await see(keeper, 'ระบบส่งให้เองในรอบถัดไป');
// without the last 14 pixels: with them shots.py turns the grey of the page into a light green
await snap(keeper, 'done', { fullPage: true, clip: { x: 0, y: 0, width: 390, height: 778 } });
await w.stop();

// ---------- the same a quarter of an hour later: the queue has sent the new room
w = await world('followup', { play: async p => {
  const { 'prod.head': boss, 'paint.keeper': painter } = await p.people(p.db);
  await approve(p.db, boss, MOVE);
  await confirm(p.db, painter, MOVE);
  await p.round(p.db, '2027-11-29 08:45');
} });
const admin = await w.open('ams.admin', '/sap/outbox/9', { device: 'pc' });
await admin.setViewportSize({ width: 1000, height: 800 });
await see(admin, 'SAP บันทึกแล้ว');
await snap(admin, 'sent', { clip: { x: 0, y: 0, width: 1000, height: 500 } });
await w.stop();
