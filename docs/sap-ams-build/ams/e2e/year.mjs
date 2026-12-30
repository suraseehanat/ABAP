// The year of the book in a real browser, with the people who do the work: the keeper asks, the head approves, the keeper
// receives; a hall without signal is counted, the rest is followed up, the round is closed; the administrator clears the queue.
//   npm run build && node e2e/year.mjs
import assert from 'node:assert/strict';
import { run, see, snap, tap, world } from './world.mjs';

const NO = 'CR-2027-01', CHAIRS = ['M-000112', 'M-000113', 'M-000127', 'M-000138', 'M-000144'];
const button = (page, name) => page.getByRole('button', { name, exact: true }).last();
const fill = (page, id, text) => page.locator(`#${id}`).locator('input, textarea').fill(text);
/** A card on the first page. The menu has entries with the same names. */
const todo = (page, title) => page.locator('.todo', { hasText: title }).click();
/** A picture from the camera of the phone. */
const photo = { name: 'photo.png', mimeType: 'image/png', buffer: Buffer.from(
  'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==', 'base64') };

async function machineMoves(w) {
  const keeper = await w.open('weld.keeper', '/scan', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
  await see(keeper, 'M-000012', 15000);                                     // the camera has read the label
  await button(keeper, 'ขอย้ายที่').click();
  await keeper.locator('#room').click();
  await keeper.getByRole('option', { name: 'W-02' }).click();
  await fill(keeper, 'reason', 'จัดสายเชื่อมใหม่');
  await button(keeper, 'ส่งคำขอ').click();
  await see(keeper, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
  await see(keeper, 'RQ-2027-0015');
  await snap(keeper, 'year-asked');

  const head = await w.open('prod.head', '/');
  await todo(head, 'อนุมัติคำขอ');
  await see(head, 'WELD / W-01 → WELD / W-02');
  await head.getByText('เครื่องเชื่อมจุด 35 kVA').first().click();
  await button(head, 'อนุมัติ').click();
  await see(head, 'รอยืนยันรับจากผู้ดูแลพื้นที่เชื่อม');

  await keeper.goto(w.url + '/receipts');
  await see(keeper, 'รอคุณรับ 1 คำขอ');
  await button(keeper, 'สแกนป้าย').click();                                 // the camera shows the same label
  await see(keeper, 'ตรวจป้ายแล้ว', 15000);
  await button(keeper, 'ยืนยันรับของ').click();
  await see(keeper, 'ส่งเข้า SAP');
  await keeper.goto(w.url + '/items/M-000012');
  await see(keeper, 'AMS จะส่งค่าของ AMS เข้า SAP ในรอบถัดไป');
  await snap(keeper, 'year-received');

  const admin = await w.open('ams.admin', '/sap/outbox', { device: 'pc' });
  await see(admin, 'ที่ตั้ง WELD / W-02');
  await snap(admin, 'year-queue');
}

/** The compressor in the painting area, read without a network. */
async function countPaint(w) {
  const page = await w.open('count.a', '/', { label: 'TC-MC-0014', name: 'เครื่องอัดลม 15 kW' });
  await page.context().clock.install({ time: new Date('2027-11-25T14:16:00+07:00') });
  await page.goto(w.url + '/count');
  await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
  await tap(page, 'PAINT');
  await see(page, 'กำลังจะนับห้องไหน');
  await page.context().setOffline(true);
  await tap(page, 'PT-01');
  await see(page, 'เครื่องอัดลม 15 kW', 15000);
  await see(page, 'รายการบอกว่าอยู่ WELD / W-01');
  await snap(page, 'year-wrong-place');
  await page.context().setOffline(false);
  await button(page, 'สแกนครบห้องแล้ว').click();
  await button(page, 'จบพื้นที่ PAINT').click();
  await button(page, 'จบพื้นที่').click();
  await see(page, 'ข้อมูลส่งครบ');
}
/** The office would take a browser too long: 47 labels, one after the other. */
async function countOffice(w) {
  const counter = await w.as('count.b'), { items } = (await counter.get(`/rounds/${NO}/list`)).body;
  const seen = items.filter(i => i.location === 'OFFICE' && ![...CHAIRS, 'M-000045'].includes(i.itemId));
  const lines = seen.map(i => ({
    lineId: crypto.randomUUID(), roundNo: NO, itemId: i.itemId, tagNo: i.tagNo, location: 'OFFICE', room: i.room,
    condition: 'ใช้งานอยู่', method: 'สแกน', countedAt: '2027-11-25T14:30:00+07:00',
  }));
  const answers = (await counter.post(`/rounds/${NO}/lines`, { lines })).body;
  assert.ok(answers.every(a => a.result === 'ตรง'));
  assert.equal((await counter.post(`/rounds/${NO}/areas/OFFICE/finish`)).body.finished, true);
}
async function until(done) {
  for (let i = 0; i < 100; i++) { if (await done()) return; await new Promise(ok => setTimeout(ok, 100)); }
  throw new Error('waited ten seconds for nothing');
}

/** Every open line gets its answer from the person who is responsible for it. */
async function followUp(w) {
  const pc = (user, path = `/rounds/${NO}`) => w.open(user, path, { device: 'pc' });
  const holder = await w.open('staff.074', '/count');
  await see(holder, 'ไม่มีใครเห็นตอนนับ');
  await holder.locator('input[type=file][capture]').last().setInputFiles(photo);
  await see(holder, 'ส่งแล้ว 1 รูป');

  const office = await pc('office.keeper');
  await see(office, 'ต้องตาม (8 ชิ้น)');
  await snap(office, 'year-follow');
  await tap(office, 'โน้ตบุ๊ก 14 นิ้ว');
  await button(office, 'รูปถูกต้อง บันทึกว่าเจอ').click();
  await see(office, 'ต้องตาม (7 ชิ้น)');
  const lost = { type: 'ตัดออก', reason: 'หาย ค้นทุกพื้นที่แล้วไม่พบ', itemIds: CHAIRS };
  const { requestNo } = (await (await w.as('office.keeper')).post('/requests', lost)).body;
  await approve(w, 'office.head', requestNo);

  const weld = await pc('weld.keeper');
  await tap(weld, 'เครื่องอัดลม 15 kW');
  await button(weld, 'ขอย้ายที่').click();
  await see(weld, 'TC-MC-0014');
  await weld.locator('#location').click();
  await weld.getByRole('option', { name: /PAINT/ }).click();
  await fill(weld, 'reason', 'พื้นที่พ่นสียกไปใช้ รู้จากการตรวจนับ');
  await button(weld, 'ส่งคำขอ').click();
  await see(weld, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
  await approve(w, 'prod.head', 'RQ-2027-0058');

  const accounting = await pc('acc.asset');                                 // here the grinder goes back to its owner
  await tap(accounting, 'เครื่องเจียร ไม่มีป้าย');
  await accounting.locator('.count-ways ui5-file-uploader input').setInputFiles(photo);
  await see(accounting, 'ตามครบแล้ว');
  return accounting;
}
async function approve(w, user, no) {
  const head = await w.open(user, `/requests/${no}`);
  await button(head, 'อนุมัติ').click();
  await until(async () => (await (await w.as(user)).get(`/requests/${no}`)).body.approvedBy === user);
}

async function close(w, accounting) {
  for (const [user, areas] of [['prod.head', ['WELD', 'PRESS', 'PAINT']], ['office.head', ['OFFICE']]]) {
    const head = await w.open(user, `/rounds/${NO}`, { device: 'pc' });
    for (const area of areas) {
      await button(head, `เซ็นรับผล ${area}`).click();
      await head.getByRole('button', { name: `เซ็นรับผล ${area}` }).waitFor({ state: 'hidden' });
    }
  }
  await accounting.reload();
  await button(accounting, 'ปิดรอบ').click();
  await see(accounting, 'ปิดรอบเมื่อ');
  await tap(accounting, 'ส่งไป SAP');
  await see(accounting, 'รอส่ง');
  await snap(accounting, 'year-closed');
}

/** Runs a part of the story in its own AMS at a scene and stops it afterwards, also when it fails. */
const at = (scene, test) => async () => {
  const w = await world(scene);
  w.round = async () => (await (await w.as('acc.asset')).get(`/rounds/${NO}`)).body;
  try { await test(w); } finally { await w.stop(); }
};
const results = r => ['ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน'].map(k => r.totals[k]);

await run({
  'February: a machine is scanned, asked for, approved, received, and waits for SAP': at('january', machineMoves),

  'November: the last areas are counted, everything is followed up, the round is closed': at('painting', async w => {
    await countPaint(w);
    await countOffice(w);
    assert.deepEqual(results(await w.round()), [54, 1, 6, 1]);
    await close(w, await followUp(w));
    const round = await w.round();
    assert.deepEqual([round.status, results(round)], ['ปิดแล้ว', [55, 1, 5, 1]]);
    const { counts } = (await (await w.as('ams.admin')).get('/outbox?status=รอส่ง')).body;
    assert.equal(counts['รอส่ง'], 12);
  }),

  'December: the administrator repairs what SAP has refused': at('closed-sent', async w => {
    const admin = await w.open('ams.admin', '/', { device: 'pc' });
    await todo(admin, 'แก้รายการที่ SAP ไม่รับ');
    await see(admin, 'มีคนเปิดทะเบียนใบนี้ค้างไว้ใน SAP');
    await snap(admin, 'year-refused');
    await admin.getByText('เก้าอี้สำนักงาน').first().click();
    await see(admin, 'ให้ทีม config เปิดช่องก่อน');
    await w.sim('field', { asset_class: '5000', field: 'counted_on', open: true });
    await button(admin, 'ส่งซ้ำ').click();
    await until(async () => (await (await w.as('ams.admin')).get('/outbox/21')).body.status === 'รอส่ง');
  }),
}, 2);
