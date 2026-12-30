// Pictures of chapter 12: one page for three people, two owners on one page, amounts with their origin, the search.
import { see, snap, world } from '../e2e/world.mjs';

/** A phone of another height: the buttons at its end move along. */
const phone = (page, height) => page.setViewportSize({ width: 390, height });
const part = (y, width, height) => ({ clip: { x: 0, y, width, height } });

const w = await world('sent');                        // 15.02.2027, the welding machine stands in W-02
for (const [name, user, item, text] of [
  ['stranger', 'staff.061', 'M-000012', 'นอกพื้นที่'],
  ['holder', 'staff.074', 'M-000045', 'อ่านจาก SAP เมื่อ'],
  ['keeper', 'weld.keeper', 'M-000012', 'อ่านจาก SAP เมื่อ'],
]) {
  const p = await w.open(user, '/items/' + item);
  await phone(p, 540);
  await see(p, text);
  await snap(p, name);
}
let p = await w.open('weld.keeper', '/items/M-000012?tab=มูลค่า');
await phone(p, 900);
await see(p, '1,160,000.00');
await snap(p, 'values', part(296, 390, 480));
p = await w.open('office.keeper', '/items?q=500003');
await see(p, 'เลขสินทรัพย์');
await snap(p, 'chairs', part(56, 390, 480));
await w.stop();

// 02.03.2027, 05:10: somebody in accounting has put the old room back into SAP
const c = await world('conflict');
p = await c.open('weld.keeper', '/items/M-000012', { device: 'pc', height: 800 });
await see(p, 'ไม่ตรงกัน');
await snap(p, 'two-owners', part(200, 1280, 490));
await c.stop();

const n = await world('november');
p = await n.open('acc.asset', '/items?q=200015-0', { device: 'pc', height: 440 });
await see(p, 'เครื่องสำรองไฟ 10 kVA');
await snap(p, 'search', part(50, 1280, 390));
await n.stop();
