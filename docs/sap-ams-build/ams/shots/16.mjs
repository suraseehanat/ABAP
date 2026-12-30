// Pictures of chapter 16: what a counter sees and when, the list that does not move, the end of an area, the result.
import { see, snap, world } from '../e2e/world.mjs';

const NO = 'CR-2027-01', count = (area, room) => `/count/${NO}/${area}${room ? `?room=${room}` : ''}`;
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
/** A part of the phone, from this height on. */
const part = (y, height) => ({ clip: { x: 0, y, width: 390, height } });

// 25.11.2027 08:00: the welding hall, from the door to the names of what is missing
const w = await world('counting');
let p = await w.open('count.a', count('WELD'));
await see(p, 'เลือกห้องที่จะนับ');
await snap(p, 'rooms');
p = await w.open('count.a', count('WELD', 'W-02'), { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
await see(p, 'เครื่องเชื่อมจุด 35 kVA');
await snap(p, 'match');
await button(p, 'สแกนครบห้องแล้ว');
await see(p, 'ยังไม่เห็น');
await snap(p, 'walked');

// a thing without a label, and a label of the other plant
p = await w.open('count.a', count('WELD', 'W-01'));
await see(p, 'ให้ QR อยู่ในกรอบ');
await button(p, 'ไม่มีป้าย');
await p.locator('#find input').fill('เครื่องเจียร');
await see(p, 'ไม่มีชิ้นนี้ในรายการ');
await snap(p, 'no-label');
p = await w.open('count.a', count('WELD', 'W-01'), { label: 'TC-VH-0005', name: 'รถยก 2.5 ตัน' });
await see(p, 'ชิ้นนี้เป็นของอีกโรงงาน');
await snap(p, 'other-plant');
await w.stop();

// somebody changes a room in SAP while the count is running
const s = await world('counting');
await s.sim('change', { asset: '200008-0', from: '2027-11-25', fields: { room: 'P-01' } });
p = await s.open('press.keeper', '/items/M-000008');
await see(p, 'เครื่องตัดเหล็ก 3 เมตร');
await button(p, 'อ่านใหม่');
await see(p, 'SAP คือ P-01');
await snap(p, 'register', part(0, 418));
p = await s.open('count.a', count('PRESS'));
await see(p, 'เลือกห้องที่จะนับ');
await snap(p, 'list', part(0, 505));
await s.stop();

// 25.11.2027 14:15: the compressor in the painting area, and an area that is finished too early
const t = await world('painting');
p = await t.open('count.a', count('PAINT', 'PT-01'), { label: 'TC-MC-0014', name: 'เครื่องอัดลม 15 kW' });
await see(p, 'รายการบอกว่าอยู่ WELD / W-01');
await snap(p, 'wrong-place');
p = await t.open('count.b', count('OFFICE'));
await see(p, 'เลือกห้องที่จะนับ');
await button(p, 'จบพื้นที่ OFFICE');
await see(p, 'ยังไม่เห็น 53 ชิ้น');
await snap(p, 'end', { clip: { x: 20, y: 180, width: 352, height: 305 } });       // the dialog alone
await button(p, 'จบพื้นที่');
await see(p, 'จบพื้นที่ OFFICE แล้ว');
await p.reload();
await see(p, 'พื้นที่นี้จบแล้ว');
const says = await p.getByText('พื้นที่นี้จบแล้ว').first().boundingBox();
await snap(p, 'ended', part(Math.round(says.y) - 18, 230));
await t.stop();

// 29.11.2027: all areas are finished. The window is narrower than a screen, so that the words can be read in print
const f = await world('followup');
p = await f.open('auditor', `/rounds/${NO}`, { device: 'pc' });
await p.setViewportSize({ width: 1080, height: 900 });
await see(p, 'หาไม่เจอ');
const end = await p.getByText('รวม', { exact: true }).last().boundingBox();
await snap(p, 'result', { clip: { x: 0, y: 48, width: 1080, height: Math.round(end.y + end.height + 14 - 48) } });
await f.stop();
