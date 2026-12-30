// Chapter 13: the request for the spot welding machine from the form to the receipt,
// the robot arm that comes along, and a notebook that changes hands.
import { see, snap, world } from '../e2e/world.mjs';
import { approve, createRequest } from '../server/requests.ts';

const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
const type = async (page, id, text) => {
  const field = page.locator(`#${id}`).locator('input, textarea').first();
  await field.fill(text);
  await field.blur();
};
const pick = async (page, id, name) => {
  await page.locator(`#${id}`).click();
  await page.getByRole('option', { name }).click();
  await page.waitForTimeout(400);                                     // the list closes slowly
};
const FORM = '/requests/new?item=M-000012&type=' + encodeURIComponent('ย้ายที่'), REQUEST = '/requests/RQ-2027-0015';
const whole = { fullPage: true };

// ---------- the form on 11.02.2027, and the machine with its arm in November
let w = await world('january', { play: async s => s.at('2027-02-11 10:18') });
let p = await w.open('weld.keeper', FORM);
await see(p, 'เครื่องเชื่อมจุด 35 kVA');
await pick(p, 'room', 'W-02');
await type(p, 'reason', 'จัดสายเชื่อมใหม่');
await type(p, 'planned', '15.02.2027');
await snap(p, 'new', whole);
await w.stop();

/** The form down to the end of the first card. */
const top = async (page, name) => {
  const card = await page.locator('section.chosen').boundingBox();
  await snap(page, name, { clip: { x: 0, y: 0, width: 390, height: card.y + card.height + 12 } });
};
w = await world('november');
p = await w.open('weld.keeper', FORM);
await see(p, 'ติดอยู่กับชิ้นนี้');
await top(p, 'arm');
await w.stop();

// ---------- one page for everybody: the buttons and the words change. A second request is refused
w = await world('asked');
for (const [user, name] of [['weld.keeper', 'asked'], ['prod.head', 'decide']]) {
  p = await w.open(user, REQUEST);
  await see(p, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
  await snap(p, name, whole);
}
p = await w.open('weld.keeper', FORM);
await see(p, 'ดู RQ-2027-0015');
await top(p, 'busy');
await w.stop();
w = await world('approved');
p = await w.open('weld.keeper', REQUEST);
await see(p, 'รอรับของ');
await snap(p, 'approved', whole);
await w.stop();

// ---------- 15.02.2027: the machine stands in W-02
w = await world('approved', { play: async s => s.at('2027-02-15 15:04') });
p = await w.open('weld.keeper', '/receipts', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
await see(p, 'รอคุณรับ 1 คำขอ');
await button(p, 'สแกนป้าย');
await see(p, 'ตรวจป้ายแล้ว');
await snap(p, 'receive', whole);
await w.stop();
w = await world('moved');
p = await w.open('weld.keeper', REQUEST);
await see(p, 'ระบบส่งให้เองในรอบถัดไป');
await snap(p, 'moved', whole);
await w.stop();

// ---------- 01.02.2027: the new holder has the notebook in his hands
const handover = async ({ db, at, people, nextRequest, stickOn }) => {
  const by = await people(db);
  await stickOn(db, by['office.keeper'], 45);
  at('2027-01-29 10:00');
  await nextRequest(db, 9);
  const no = await createRequest(db, by['staff.061'],
    { type: 'ส่งมอบ', reason: 'เปลี่ยนคนใช้เครื่อง', itemIds: ['M-000045'], to: { holderNo: '10000074' } });
  at('2027-02-01 09:00');
  await approve(db, by['office.head'], no);
  at('2027-02-01 10:28');
};
w = await world('firstread', { play: handover });
p = await w.open('staff.074', '/receipts?no=RQ-2027-0009');
await see(p, 'ยังไม่ได้สแกนป้าย');
await snap(p, 'holder', whole);
await type(p, 'tag', 'TC-IT-0015');
await button(p, 'ตรวจ');
await see(p, 'ตรวจป้ายแล้ว');
await snap(p, 'holder-ok', whole);
await w.stop();
process.exit(0);
