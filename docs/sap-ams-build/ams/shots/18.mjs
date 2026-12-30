// Pictures of chapter 18: who follows what, a notebook that is proved by a photo,
// the areas a head can sign, and what SAP hears about its twelve numbers.
import { see, snap, tap, world } from '../e2e/world.mjs';
import { picture } from '../story/picture.ts';

const ROUND = '/rounds/CR-2027-01', TOP = 48, WIDTH = 1080;
/** A PC window that is narrower than a screen, so that the words can be read in print. */
const desk = async (w, user, path, wait) => {
  const page = await w.open(user, path, { device: 'pc' });
  await page.setViewportSize({ width: WIDTH, height: 900 });
  await see(page, wait);
  return page;
};
/** The page from this height down to this element, without the bar of the app. */
async function part(page, name, element, from = TOP, space = 14) {
  await page.setViewportSize({ width: WIDTH, height: 1500 });
  await page.waitForTimeout(300);
  const end = await element.boundingBox();
  await snap(page, name, { clip: { x: 0, y: from, width: WIDTH, height: Math.round(end.y + end.height + space - from) } });
}

// ---------- 29.11.2027 08:30: eight things without an answer
const f = await world('followup');
const keeper = await desk(f, 'office.keeper', ROUND, 'รอคุณตาม (6 ชิ้น)');
await part(keeper, 'follow', keeper.getByText('RQ-2027-0057 รออนุมัติ').last());

const head = await desk(f, 'prod.head', ROUND, 'เซ็นรับผล PAINT');
const title = await head.getByText('ผลตามพื้นที่').boundingBox();
await part(head, 'sign', head.getByText('รวม', { exact: true }).last(), Math.round(title.y) - 14);

const holder = await f.open('staff.074', '/count');
await see(holder, 'ไม่มีใครเจอของที่คุณถืออยู่');
await snap(holder, 'holder', { clip: { x: 0, y: 0, width: 390, height: 300 } });
const png = { name: 'photo.png', mimeType: 'image/png', buffer: picture({ tag: 'TC-IT-0015', serial: 'NB14-2606-815' }) };
await holder.locator('input[type=file][capture]').last().setInputFiles(png);
await see(holder, 'ส่งแล้ว 1 รูป');
await keeper.reload();
await see(keeper, 'รอคุณตาม');
await tap(keeper, 'โน้ตบุ๊ก 14 นิ้ว');
await see(keeper, 'รูปถูกต้อง บันทึกว่าเจอ');
await keeper.waitForTimeout(800);
const box = await keeper.getByRole('dialog').first().boundingBox();
const note = await keeper.getByText('ผู้ถือครองอยู่นอกสถานที่ รอรูป').last().boundingBox();
await snap(keeper, 'photo', { clip: { x: box.x, y: box.y, width: box.width, height: note.y + 60 - box.y } });
await f.stop();

// ---------- 01.12.2027 15:16: closed at 14:55, and sent twice since then
const c = await world('closed-sent');
const accounting = await desk(c, 'acc.asset', ROUND, 'ปิดรอบเมื่อ');
await tap(accounting, 'ส่งไป SAP');
await see(accounting, 'ช่องนี้แก้ไม่ได้');
await part(accounting, 'to-sap', accounting.getByText('ช่องนี้แก้ไม่ได้').last());
const admin = await desk(c, 'ams.admin', '/sap/outbox/21', 'ให้ทีม config เปิดช่องก่อน');
await part(admin, 'refused', admin.getByText('คนที่ต้องทำ').last(), TOP, 18);
await c.stop();
process.exit(0);
