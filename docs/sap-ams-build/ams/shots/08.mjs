// Pictures of chapter 08: python3 shots.py 08
// One reading that finds a new location and a cost center with a new name, a room
// with a similar name, and the list people choose a room from.
import { see, snap, world } from '../e2e/world.mjs';

const w = await world('january');
const put = (table, row) => w.sim('put', { table, row });
await put('T499S', { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' });
// from 1 July 2027 the cost center 1030 has another name, so SAP has two rows of it
const cc = { kokrs: '1000', kostl: '0000001030' }, old = { ...cc, datbi: '20270630' }, next = { ...cc, datbi: '99991231' };
await put('CSKS', { ...old, datab: '20170101', bukrs: '1000' });
await put('CSKS', { ...next, datab: '20270701', bukrs: '1000' });
await put('CSKT', { ...old, spras: 'E', ktext: 'Warehouse Bangna' });
await put('CSKT', { ...next, spras: 'E', ktext: 'Bangna logistics' });

const pc = await w.open('ams.admin', '/codes', { device: 'pc' });
await pc.setViewportSize({ width: 1060, height: 900 });               // narrower, so that the text can be read in the book
await pc.getByRole('button', { name: 'อ่านรหัสจาก SAP ใหม่', exact: true }).click();
await see(pc, 'มีที่ตั้งใหม่รอเปิดใช้ 1 รหัส');
const end = await pc.locator('section.card').last().boundingBox();
await snap(pc, 'codes', { clip: { x: 0, y: 48, width: 1060, height: end.y + end.height - 48 + 14 } });

await pc.getByRole('row').filter({ hasText: 'WELD' }).getByRole('button', { name: 'เพิ่มห้อง' }).click();
await pc.locator('#room input').fill('W02');
await see(pc, 'ชื่อคล้ายกับ W-02');
await pc.waitForTimeout(500);                                         // the dialog opens slowly
const box = await pc.getByRole('dialog').boundingBox();
await snap(pc, 'similar', { clip: { x: box.x, y: box.y, width: box.width, height: box.height } });

const phone = await w.open('weld.keeper', `/requests/new?item=M-000012&type=${encodeURIComponent('ย้ายที่')}`);
await see(phone, 'ย้ายไปที่');
await phone.locator('#room').click();
await see(phone, 'ไม่ระบุห้อง');
await snap(phone, 'choose-room', { clip: { x: 0, y: 0, width: 390, height: 216 } });
await w.stop();
