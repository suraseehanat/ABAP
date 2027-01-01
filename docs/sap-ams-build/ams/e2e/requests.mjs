// Requests as people make them: the keeper and the head on the phone, accounting on the PC.
// AMS starts from its own prepared database, so this test does not need the story of the book.
import assert from 'node:assert/strict';
import { mkdtempSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { migrate, openDb } from '../server/db.ts';
import { seed } from '../story/seed.ts';
import { run, see, snap, tap, world } from './world.mjs';

/** The sample company in February, after SAP was read once: the cost center tells who approves. */
async function company() {
  const dir = mkdtempSync(join(tmpdir(), 'ams-requests-')), db = await openDb(undefined, dir);
  await migrate(db);
  await seed(db);
  await db.q(`insert into ams_item (item_id, parent_item_id, tag_no, name, status, plant, location, room)
              values ('M-000013', 'M-000012', 'TC-MC-0013', 'แขนกลหยิบชิ้นงาน', 'พร้อมใช้', '1000', 'WELD', 'W-01')`);
  await db.q(`insert into ams_sap_link values ('M-000013', '1000', '000000200012', '0001', '2027-01-20', null, 'ซื้อเข้า')`);
  await db.q(`insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                                         cost_center, plant, quantity, apc, nbv, read_at)
              select company_code, asset_no, sub_no, '01', 'plan', '2027-12-31'::date, '00002000', 'x',
                     case when max(location) = 'OFFICE' then '0000001040' else '0000001010' end, '1000', count(*), 90000, 60000,
                     '2027-02-15T05:00:00+07:00'::timestamptz
              from ams_sap_link join ams_item using (item_id) group by 1, 2, 3`);
  await db.q(`select setval('ams_request_no', 14)`);
  await db.close();
  return world('', { sap: false, env: { AMS_DATA: dir, AMS_NOW: '2027-02-15T15:00:00+07:00' } });
}
/** Every test has its own company, and its programs end with it, also when the test fails. */
const inCompany = test => async () => { const w = await company(); try { return await test(w); } finally { await w.stop(); } };

const pick = async (page, id, text) => {
  await page.locator(`#${id}`).click();
  await page.getByRole('option', { name: text }).click();
};
const write = (page, id, text) => page.locator(`#${id}`).locator('input, textarea').fill(text);
const button = (page, name) => page.locator('.page').getByRole('button', { name, exact: true });   // not the bar at the top
/** The whole page in one picture. The phone gets longer for it, so that the bar at the bottom does not lie on the text. */
const all = async (page, name) => {
  const before = page.viewportSize(), height = await page.evaluate(() => document.querySelector('.page').scrollHeight + 44);
  await page.setViewportSize({ ...before, height: Math.max(before.height, height) });
  await snap(page, name);
  await page.setViewportSize(before);
};
const fits = async page => assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
/** Asks through the API and gets it approved, for tests that start later in the story. */
const approved = async (w, asker, head, body) => {
  const { body: r } = await (await w.as(asker)).post('/requests', { reason: 'จัดผังใหม่', ...body });
  assert.ok(r.requestNo, JSON.stringify(r));
  assert.equal((await (await w.as(head)).post(`/requests/${r.requestNo}/approve`)).status, 200);
  return r.requestNo;
};
/** A photo of the machine, so that the head sees what is to be moved. */
const photo = async (w, itemId, keeper) => {
  const page = await w.open(keeper, '/');
  await page.evaluate(async id => {
    const c = Object.assign(document.createElement('canvas'), { width: 800, height: 600 }), x = c.getContext('2d');
    x.fillStyle = '#c9d2d9'; x.fillRect(0, 0, 800, 600); x.fillStyle = '#2f5f86'; x.fillRect(250, 120, 300, 420);
    x.fillStyle = '#f2b705'; x.fillRect(340, 60, 120, 90); x.fillStyle = '#23303a'; x.fillRect(300, 330, 200, 40);
    const body = await new Promise(ok => c.toBlob(ok, 'image/jpeg'));
    const headers = { 'x-ams': '1', 'content-type': 'image/jpeg' };
    await fetch(`/api/items/${id}/files?kind=${encodeURIComponent('รูปทั้งเครื่อง')}`, { method: 'POST', body, headers });
  }, itemId);
};

await run({
  'a machine moves to the next room and takes its arm along': inCompany(async w => {
    await photo(w, 'M-000012', 'weld.keeper');
    const keeper = await w.open('weld.keeper', '/requests/new?item=M-000012&type=ย้ายที่');
    await see(keeper, 'แขนกลหยิบชิ้นงาน');
    await write(keeper, 'tag', 'TC-MC-0013');          // scanned as well, although it already comes along
    await button(keeper, 'ค้นหา').click();
    await keeper.waitForTimeout(300);
    assert.equal(await keeper.locator('.chosen').count(), 1);
    await snap(keeper, '01-new');
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'เลือกห้องปลายทาง');             // sent without a room it would lose the one it has, also in SAP
    await pick(keeper, 'room', 'W-02');
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'ใส่เหตุผล');
    await write(keeper, 'reason', 'จัดผังใหม่ให้ใกล้สายประกอบ');
    await all(keeper, '02-new-filled');
    await fits(keeper);
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
    await all(keeper, '03-asked');
    await fits(keeper);

    const head = await w.open('prod.head', '/approvals');
    await see(head, 'WELD / W-01 → WELD / W-02');
    await snap(head, '04-approvals');
    await head.getByText('เครื่องเชื่อมจุด 35 kVA').first().click();
    await button(head, 'อนุมัติ').click();
    await see(head, 'รอยืนยันรับจากผู้ดูแลพื้นที่เชื่อม');
    await all(head, '05-approved');

    const receiver = await w.open('weld.keeper', '/receipts', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
    await see(receiver, 'รอคุณรับ 1 คำขอ');
    await snap(receiver, '06-receipts');
    await button(receiver, 'สแกนป้าย').click();
    await see(receiver, 'ตรวจป้ายแล้ว', 15000);
    await all(receiver, '07-receive');
    await fits(receiver);
    await button(receiver, 'ยืนยันรับของ').click();
    await see(receiver, 'ส่งเข้า SAP');
    await all(receiver, '08-done');
    const { body } = await (await w.as('weld.keeper')).get('/items/M-000013');
    assert.equal(body.room, 'W-02');
  }),

  'a laptop changes hands, only the new holder can confirm, and only with the label': inCompany(async w => {
    const giver = await w.open('staff.061', '/requests/new?item=M-000045');
    await see(giver, 'TC-IT-0015');
    await write(giver, 'person', '074');
    await button(giver, 'ค้นหา').last().click();
    await giver.getByText('พนักงาน 10000074').click();
    await write(giver, 'reason', 'ย้ายไปทำงานส่วนวางแผน');
    await all(giver, '11-handover');
    await button(giver, 'ส่งคำขอ').click();
    await see(giver, 'รออนุมัติจากหัวหน้าสำนักงาน');
    await fits(giver);
    await (await w.as('office.head')).post('/requests/RQ-2027-0015/approve');

    const receiver = await w.open('staff.074', '/receipts');
    await receiver.getByText('โน้ตบุ๊ก 14 นิ้ว').click();
    await see(receiver, 'สแกนหรือพิมพ์เลขป้ายของสิ่งที่ได้รับ');
    assert.ok(await button(receiver, 'ยืนยันรับของ').isDisabled());
    await write(receiver, 'tag', 'TC-IT-0011');
    await button(receiver, 'ตรวจ').click();
    await see(receiver, 'ไม่ใช่ของในคำขอนี้');
    await write(receiver, 'tag', 'tc-it-0015');
    await button(receiver, 'ตรวจ').click();
    await see(receiver, 'ตรวจป้ายแล้ว');
    await all(receiver, '12-receive-laptop');
    await button(receiver, 'ยืนยันรับของ').click();
    await see(receiver, 'พนักงาน 10000074 · 15.02.2027 15:00');
    await all(receiver, '13-received');
    await fits(receiver);
  }),

  'a refused request says why, and the item is free again': inCompany(async w => {
    const { body: r } = await (await w.as('press.keeper')).post('/requests',
      { type: 'ย้ายที่', reason: 'ใกล้เครื่องพับ', itemIds: ['M-000007'], to: { location: 'PRESS', room: 'P-02' } });
    const busy = await w.open('press.keeper', '/requests/new?item=M-000007&type=ย้ายที่');
    await see(busy, `ดู ${r.requestNo}`);
    await all(busy, '21-busy');
    const head = await w.open('prod.head', `/requests/${r.requestNo}`);
    await button(head, 'ไม่อนุมัติ').click();
    await write(head, 'why', 'ห้อง P-02 รับน้ำหนักเพิ่มไม่ได้');
    await snap(head, '22-refuse');
    await head.locator('ui5-dialog').getByRole('button', { name: 'ไม่อนุมัติ', exact: true }).click();
    await see(head, 'ห้อง P-02 รับน้ำหนักเพิ่มไม่ได้');
    await busy.goto(`${w.url}/requests`);
    await see(busy, '15.02.2027 ห้อง P-02');
    await busy.getByText('ทั้งหมด').click();
    await busy.waitForURL('**/requests?box=all');
    await snap(busy, '23-list');
    await busy.getByText('เครื่องอัดไฮดรอลิก 60 ตัน').click();
    await see(busy, 'ห้อง P-02 รับน้ำหนักเพิ่มไม่ได้');
    await all(busy, '24-refused');
  }),

  'the network is gone while sending: nothing typed is lost, and nothing is sent twice': inCompany(async w => {
    const keeper = await w.open('press.keeper', '/requests/new');
    await write(keeper, 'tag', 'เครื่อง');
    await button(keeper, 'ค้นหา').click();
    await see(keeper, 'แตะชิ้นที่ต้องการ');
    await snap(keeper, '31-search');
    await keeper.getByText('เครื่องพับเหล็ก 100 ตัน').click();
    await pick(keeper, 'location', 'PAINT Painting area');
    await pick(keeper, 'room', 'ไม่ระบุห้อง');
    await write(keeper, 'reason', 'งานตู้ใหญ่');
    await keeper.context().setOffline(true);
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'ต่อระบบไม่ได้');
    await keeper.context().setOffline(false);
    // the request arrives, but its answer gets lost
    await keeper.route('**/api/requests', async route => { await route.fetch(); await route.abort(); }, { times: 1 });
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'ต่อระบบไม่ได้');
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'มีคำขอที่ยังไม่จบ');
    await snap(keeper, '32-lost-answer');
    const { body } = await (await w.as('press.keeper')).get('/requests?box=mine');
    assert.equal(body.length, 1);
  }),

  'the login ends while a form is open: it says so, and what was typed is still there after the next login': inCompany(async w => {
    const keeper = await w.open('office.keeper', '/requests/new?type=ตัดออก');
    await write(keeper, 'tag', 'เก้าอี้');
    await button(keeper, 'ค้นหา').click();
    await see(keeper, 'แสดงแค่ 20 ชิ้นแรก');
    assert.equal(await keeper.locator('#tag input').inputValue(), 'เก้าอี้');
    await keeper.getByText('TC-FN-0112').click();
    await keeper.locator('.chosen').waitFor();
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'เลือกเหตุที่ตัดออก');
    await pick(keeper, 'cause', 'หาย');
    await write(keeper, 'reason', 'ค้นทุกพื้นที่แล้วไม่พบ');
    await keeper.context().clearCookies();
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'หมดเวลาล็อกอินแล้ว');
    await snap(keeper, '51-login-over');
    await keeper.getByRole('button', { name: 'ล็อกอิน', exact: true }).click();
    await write(keeper, 'p', 'demo');
    await snap(keeper, '52-login-again');
    await keeper.getByRole('button', { name: 'เข้าสู่ระบบ' }).click();
    await keeper.getByText('หมดเวลาล็อกอินแล้ว').waitFor({ state: 'hidden' });
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'รออนุมัติจากหัวหน้าสำนักงาน');
    await see(keeper, 'ค้นทุกพื้นที่แล้วไม่พบ');
  }),

  'five chairs are written off: accounting enters the document on the PC': inCompany(async w => {
    const keeper = await w.open('office.keeper', '/requests/new?type=ตัดออก');
    for (const tag of ['TC-FN-0112', 'TC-FN-0113', 'TC-FN-0127', 'TC-FN-0138', 'TC-FN-0144']) {
      await write(keeper, 'tag', tag);
      await button(keeper, 'ค้นหา').click();
      await see(keeper, `${tag} · OFFICE`);
    }
    await pick(keeper, 'cause', 'หาย');
    await write(keeper, 'reason', 'ค้นทุกพื้นที่แล้วไม่พบ');
    await all(keeper, '41-chairs');
    await button(keeper, 'ส่งคำขอ').click();
    await see(keeper, 'รออนุมัติจากหัวหน้าสำนักงาน');
    const head = await w.open('office.head', '/requests/RQ-2027-0015');
    await see(head, '5 จาก 50 ชิ้น');
    await all(head, '42-chairs-decide');
    await button(head, 'อนุมัติ').click();
    await see(head, 'รอเลขเอกสาร SAP จากบัญชีสินทรัพย์');

    const accounting = await w.open('acc.asset', '/requests', { device: 'pc' });
    await accounting.getByText('เก้าอี้สำนักงาน และอีก 4 ชิ้น').click();
    await write(accounting, 'doc', '100000289');
    await all(accounting, '43-post');
    await button(accounting, 'บันทึกและปิดคำขอ').click();
    await see(accounting, 'เสร็จ');
    await see(accounting, '100000289');
    await all(accounting, '44-posted');
  }),

  'a late confirmation goes into the history only': inCompany(async w => {
    const move = (location, room) => approved(w, 'press.keeper', 'prod.head',
      { type: 'ย้ายที่', itemIds: ['M-000008'], to: { location, room } });
    await (await w.as('press.keeper')).post(`/requests/${await move('PRESS', 'P-01')}/confirm`);
    const second = await move('WELD', 'W-02');
    const keeper = await w.open('weld.keeper', `/receipts?no=${second}`);
    await write(keeper, 'came', '05.01.2027');
    await keeper.locator('#came').press('Tab');
    await see(keeper, 'เกิน 30 วันแล้ว');
    await button(keeper, 'ยืนยันรับของ').click();
    await see(keeper, 'ย้ายครั้งล่าสุดวันที่ 15.02.2027');
    await all(keeper, '51-late');
    await button(keeper, 'บันทึกย้อนหลัง').click();
    await see(keeper, 'บัญชีสินทรัพย์แทรกช่วงนี้ใน AS02 เอง');
    await all(keeper, '52-late-done');
    assert.equal((await (await w.as('press.keeper')).get('/items/M-000008')).body.room, 'P-01');
  }),

  'an empty list tells what would stand there, and a withdrawn request is closed': inCompany(async w => {
    const head = await w.open('prod.head', '/approvals');
    const keeper = await w.open('press.keeper', '/requests');
    const staff = await w.open('staff.074', '/receipts');
    await see(head, 'ไม่มีคำขอรออนุมัติ');
    await snap(head, '61-no-approvals');
    await see(keeper, 'คุณยังไม่มีคำขอ');
    await snap(keeper, '62-no-requests');
    await see(staff, 'ไม่มีของรอรับ');
    const { body: r } = await (await w.as('press.keeper')).post('/requests',
      { type: 'ย้ายที่', reason: 'ลองที่ใหม่', itemIds: ['M-000006'], to: { location: 'PRESS', room: 'P-02' } });
    await keeper.goto(`${w.url}/requests/${r.requestNo}`);
    await button(keeper, 'ยกเลิกคำขอ').click();
    await snap(keeper, '63-withdraw');
    await keeper.locator('ui5-dialog').getByRole('button', { name: 'ยกเลิกคำขอ', exact: true }).click();
    await see(keeper, 'ผู้ดูแลพื้นที่ปั๊มเหล็ก · 15.02.2027 15:00');
    await staff.goto(`${w.url}/requests/${r.requestNo}`);
    await see(staff, 'ไม่พบคำขอนี้');
  }),
}, 2);
