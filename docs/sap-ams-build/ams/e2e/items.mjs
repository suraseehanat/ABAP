// The pages for looking things up, used the way people use them: phone in the hall, PC in the office.
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setNow } from '../server/clock.ts';
import { migrate, openDb } from '../server/db.ts';
import { assetKey, seed } from '../story/seed.ts';
import { run, see, snap, tap, world } from './world.mjs';

// number, class, cost center, location, room, holder, tag, serial, cost, book value 31.12.2026, plan 31.12.2027, plan of area 15
const COPY = [
  ['200005-0', '2000', '1010', 'WELD', 'W-01', null, 'TC-MC-0005', 'MG-2212-114', 600000, 120000, 0, 0],
  ['200012-0', '2000', '1010', 'WELD', 'W-01', null, 'TC-MC-0012', 'SW35-2611-078', 1200000, 1180000, 940000, 944876.71],
  ['320015-0', '3200', '1040', 'OFFICE', 'B-201', '10000061', 'TC-IT-0015', 'NB14-2606-815', 36000, 30000, 18000, 18000],
  ['500003-0', '5000', '1040', 'OFFICE', 'B-201', null, null, null, 90000, 60000, 30000, 30000],
];
/** A database on disk with the company and a copy of SAP, ready for the server of one test. */
async function office(more = []) {
  const AMS_DATA = mkdtempSync(join(tmpdir(), 'ams-items-')), db = await openDb('', AMS_DATA);
  await migrate(db);
  setNow('2027-01-11T08:00:00+07:00');
  await seed(db);
  for (const [no, cls, cc, location, room, holder, tag, serial, apc, booked, plan, tax] of COPY) {
    const k = assetKey(no);
    for (const [area, type, day, nbv] of [['01', 'posted', '2026-12-31', booked], ['01', 'plan', '2027-12-31', plan], ['15', 'plan', '2027-12-31', tax]])
      await db.q(`insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description, cost_center, plant, location, room,
                    holder_no, tag_no, serial_no, quantity, first_acq_date, apc, nbv, read_at)
                  values ($1, $2, $3, $4, $5, $6, $7, 'Text of SAP', $8, '1000', $9, $10, $11, $12, $13, $14, '2026-12-09', $15, $16, '2027-01-12T05:00:00+07:00')`,
        [k.companyCode, k.assetNo, k.subNo, area, type, day, cls.padStart(8, '0'), cc.padStart(10, '0'), location, room, holder, tag, serial, no === '500003-0' ? 50 : 1, apc, nbv]);
  }
  for (const sql of more) await db.q(sql);
  await db.close();
  return world('', { sap: false, env: { AMS_DATA, AMS_NOW: '2027-01-12T08:30:00+07:00' } });
}
const during = async (w, test) => { try { await test(w); } finally { await w.stop(); } };
const field = (page, id) => page.locator(`#${id}`).locator('input').first();
const picture = async page => ({ name: 'machine.jpg', mimeType: 'image/jpeg', buffer: await page.screenshot({ type: 'jpeg' }) });

/** Nothing may stand wider than the screen: on a phone the page would slide sideways under the thumb. */
const fits = async page => assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), 'wider than the screen: ' + page.url());

await run({
  'phone: from the home page to a machine, and a wrong serial number is put right': async () => during(await office(), async w => {
    const page = await w.open('weld.keeper', '/');
    await see(page, 'ไม่มีงานค้าง'); await snap(page, 'phone-todo-empty');
    await tap(page, 'ค้นหาของ'); await see(page, '2 ชิ้น'); await fits(page); await snap(page, 'phone-list');
    const filter = page.getByRole('button', { name: 'ตัวกรอง' });
    await filter.click(); await snap(page, 'phone-filter'); await filter.click();
    await tap(page, 'เครื่องเชื่อมจุด 35 kVA'); await see(page, 'สำเนาจาก SAP'); await fits(page); await snap(page, 'phone-item', { fullPage: true });
    await tap(page, 'แก้ข้อมูล');
    await field(page, 'serial').fill('SW35-2611-087'); await snap(page, 'phone-correct');
    await tap(page, 'บันทึก');
    await see(page, 'AMS จะส่งค่าของ AMS เข้า SAP ในรอบถัดไป'); await snap(page, 'phone-difference', { fullPage: true });
    await page.getByRole('tab', { name: 'ประวัติ' }).click();
    await see(page, 'แก้ข้อมูล serial number จาก SW35-2611-078 เป็น SW35-2611-087'); await snap(page, 'phone-history', { fullPage: true });
    await page.reload(); await see(page, 'แก้ข้อมูล serial number');                        // the tab stands in the address
    await tap(page, 'ขอย้ายที่'); await page.waitForURL(url => decodeURIComponent(url.search) === '?item=M-000012&type=ย้ายที่');
  }),
  'phone: a photo that got lost on the way is sent again and arrives once': async () => during(await office(), async w => {
    const page = await w.open('weld.keeper', '/items/M-000012?tab=รูปและเอกสาร');
    await see(page, 'ยังไม่มีรูปหรือเอกสาร'); await snap(page, 'phone-files-empty', { fullPage: true });
    await page.route('**/files?*', route => route.abort());
    await page.locator('input[type=file]').setInputFiles(await picture(page));
    await see(page, 'ต่อระบบไม่ได้'); await snap(page, 'phone-files-lost', { fullPage: true });
    await page.unroute('**/files?*');
    await tap(page, 'ส่งไฟล์เดิมอีกครั้ง'); await see(page, 'โดยผู้ดูแลพื้นที่เชื่อม'); await snap(page, 'phone-files', { fullPage: true });
    assert.equal((await (await w.as('weld.keeper')).get('/items/M-000012/files')).body.length, 1);
    await page.locator('.item-head img').waitFor();
  }),
  'phone: when SAP does not answer, the copy of the morning stays on the screen': async () => during(await office(), async w => {
    const page = await w.open('weld.keeper', '/items/M-000012?tab=มูลค่า');
    await see(page, '1,180,000.00 บาท');
    await page.route('**/refresh', route => route.fulfill({ status: 502, json: { error: 'sap_unreachable' } }));
    await tap(page, 'อ่านใหม่'); await see(page, 'SAP ไม่ตอบ'); await see(page, '1,180,000.00 บาท');
    await snap(page, 'phone-sap-down');
    let asked = 0;
    await page.unroute('**/refresh'); await page.route('**/refresh', route => { asked++; return route.fulfill({ json: {} }); });
    await tap(page, 'อ่านใหม่'); await page.getByText('SAP ไม่ตอบ').waitFor({ state: 'hidden' });
    assert.equal(asked, 1);
  }),
  'phone: two keepers correct the same field, the second one sees what the first one wrote': async () => during(await office(), async w => {
    const page = await w.open('weld.keeper', '/items/M-000012');
    await tap(page, 'แก้ข้อมูล'); await field(page, 'name').fill('เครื่องเชื่อมจุด ข');
    await (await w.as('weld.keeper')).post('/items/M-000012', { name: { was: 'เครื่องเชื่อมจุด 35 kVA', now: 'เครื่องเชื่อมจุด ก' } });
    await tap(page, 'บันทึก'); await see(page, 'มีคนแก้ช่องเดียวกันไปก่อนแล้ว'); await snap(page, 'phone-correct-late');
    await page.locator('ui5-dialog ui5-button').filter({ hasText: 'ยกเลิก' }).first().click(); await see(page, 'เครื่องเชื่อมจุด ก');
  }),
  'phone: a holder sees his notebook without amounts, and only whom to ask about somebody else\'s machine': async () => during(await office(), async w => {
    const page = await w.open('staff.061', '/items');
    await see(page, '1 ชิ้น'); await tap(page, 'โน้ตบุ๊ก 14 นิ้ว'); await see(page, 'สำเนาจาก SAP');
    assert.equal(await page.getByRole('tab', { name: 'มูลค่า' }).count(), 0);
    assert.doesNotMatch(await page.locator('footer').innerHTML(), /ขอย้ายที่/);
    await snap(page, 'phone-holder', { fullPage: true });
    await page.goto(w.url + '/items/M-000012'); await see(page, 'ติดต่อเรื่องของชิ้นนี้'); await snap(page, 'phone-other-area');
    assert.equal(await page.getByRole('tab').count(), 0);
    await page.goto(w.url + '/items/M-999999'); await see(page, 'ไม่พบของชิ้นนี้'); await snap(page, 'phone-unknown');
  }),
  'phone: a new page and an error reach everybody, also without looking': async () => during(await office(), async w => {
    const page = await w.open('weld.keeper', '/items');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA'); assert.equal(await page.title(), 'ค้นหาและรายการ · AMS');
    await page.locator('ui5-li-custom', { hasText: 'เครื่องเชื่อมจุด 35 kVA' }).first().evaluate(row => row.focus());
    await page.keyboard.press('Enter'); await see(page, 'สำเนาจาก SAP');
    assert.equal(await page.title(), 'หน้าเครื่อง · AMS');
    assert.equal(await page.evaluate(() => document.activeElement.textContent), 'หน้าเครื่อง');
    assert.equal(await page.getByRole('heading', { level: 1 }).count(), 1);
    await page.evaluate(() => scrollTo(0, 500)); await tap(page, 'อ่านใหม่');
    const error = page.getByRole('alert').filter({ hasText: 'SAP ไม่ตอบ' }); await error.waitFor();
    const { y } = await error.boundingBox(); assert.ok(y > 0 && y < 664, `the message stands at ${y}`);
    for (const b of await page.locator('footer ui5-button, .shell ui5-button').all()) assert.ok((await b.boundingBox()).height >= 48);
  }),
  'every page says that the server has failed, and offers to try again': async () => during(await office(), async w => {
    const pages = { 'weld.keeper': ['/', '/items', '/items/M-000012', '/requests', '/requests/RQ-2027-0001', '/receipts', '/labels', '/labels/reprint?tag=TC-MC-0012',
      '/conflicts', '/count', '/count/CR-2027-01/WELD', '/rounds', '/rounds/CR-2027-01'], 'prod.head': ['/approvals'],
    'acc.asset': ['/sap/outbox', '/sap/outbox/1', '/sap/sync', '/sap/events', '/sap/values'], 'ams.admin': ['/codes'] };
    await Promise.all(Object.entries(pages).map(async ([user, paths]) => {
      const page = await w.open(user, '/');
      await page.route(url => url.pathname.startsWith('/api/') && url.pathname !== '/api/me', route => route.fulfill({ status: 500, json: { error: 'server' } }));
      for (const path of paths) {
        await page.goto(w.url + path);
        for (const text of ['ระบบมีปัญหา', 'ลองใหม่']) await see(page, text).catch(() => { throw new Error(`${path}: no "${text}"`); });
        assert.equal(await page.getByText('กำลังโหลด', { exact: true }).count(), 0, path);
      }
    }));
  }),
  'pc: a location code that two plants use': async () => during(await office([
    `insert into ams_ref_location values ('1100', 'PRESS', 'Bangna press', 'ใช้อยู่')`,
    `insert into ams_ref_location values ('1100', 'YARD 2', 'Bangna yard', 'ใช้อยู่')`,
    `insert into ams_room values ('1100', 'PRESS', 'B-01')`,
    `insert into ams_item (item_id, name, status, plant, location, room)
     values ('M-000900', 'เครื่องปั๊มบางนา', 'พร้อมใช้', '1100', 'PRESS', 'B-01')`,
  ]), async w => {
    const page = await w.open('acc.asset', '/items', { device: 'pc' }); await see(page, '63 ชิ้น');
    const choose = async (label, text) => {
      await page.locator(`ui5-select[accessible-name="${label}"]`).click();
      await page.getByRole('option', { name: text, exact: true }).click();
    };
    const address = question => page.waitForURL(url => url.search === question);
    await choose('ที่ตั้ง', 'PRESS (1100)'); await see(page, '1 ชิ้น'); await see(page, 'เครื่องปั๊มบางนา');
    await snap(page, 'pc-two-plants');
    await choose('ห้อง', 'B-01'); await address('?plant=1100&location=PRESS&room=B-01'); await see(page, '1 ชิ้น');
    await choose('ที่ตั้ง', 'PRESS (1000)'); await see(page, '5 ชิ้น');
    await choose('ที่ตั้ง', 'WELD'); await address('?plant=1000&location=WELD');     // one plant, so no number
    await choose('ที่ตั้ง', 'YARD 2'); await address('?plant=1100&location=YARD+2');   // SAP allows the blank
    await choose('ที่ตั้ง', 'ทั้งหมด'); await see(page, '63 ชิ้น'); await address('');
    await page.goto(w.url + '/items?location=PRESS'); await see(page, '6 ชิ้น');  // an old link knows no plant
  }),
  'pc: accounting filters, reloads, reads the sum and takes the list to Excel': async () => during(await office(), async w => {
    const page = await w.open('acc.asset', '/items', { device: 'pc' });
    await see(page, '62 ชิ้น'); await see(page, 'จาก 4 เลขสินทรัพย์'); await snap(page, 'pc-list');
    const statuses = page.locator('ui5-select[accessible-name="สถานะของชิ้น"] ui5-option');
    assert.deepEqual(await statuses.allTextContents(),       // only what AMS can set
      ['ยังไม่ตัดออก', 'ทุกสถานะ', 'ยังไม่ส่งมอบ', 'พร้อมใช้', 'หาไม่เจอ', 'รอตัดออก', 'ตัดออกแล้ว']);
    await tap(page, 'ถัดไป'); await see(page, '31–60 จาก 62');
    await page.locator('ui5-select[accessible-name="ที่ตั้ง"]').click(); await page.locator('ui5-option').filter({ hasText: 'PRESS' }).click();
    await see(page, '5 ชิ้น'); assert.match(page.url(), /location=PRESS/); assert.doesNotMatch(page.url(), /page=/);
    await page.reload(); await see(page, '5 ชิ้น'); await snap(page, 'pc-filter');
    await page.locator('ui5-table-row').filter({ hasText: 'เครื่องเจาะ' }).click(); await see(page, 'สำเนาจาก SAP');
    await page.goBack(); await see(page, '5 ชิ้น');                                   // back leads to the same filter
    await page.goto(w.url + '/items'); await see(page, '62 ชิ้น');
    await page.getByRole('searchbox', { name: 'ค้นหา' }).fill('500003-0'); await page.keyboard.press('Enter');
    await see(page, 'มูลค่าสุทธิรวม 60,000.00 บาท จาก 1 เลขสินทรัพย์');
    const [file] = await Promise.all([page.waitForEvent('download'), tap(page, 'ส่งออก Excel')]);
    const text = readFileSync(await file.path(), 'utf8');
    assert.equal(text[0], '\uFEFF'); assert.equal(text.trim().split('\r\n').length, 51); assert.match(text, /"เก้าอี้สำนักงาน"/); assert.doesNotMatch(text, /60,?000/);
    await page.goto(w.url + '/items?q=ไม่มีของชื่อนี้'); await see(page, 'ไม่พบของตามที่เลือก'); await snap(page, 'pc-list-empty');
  }),
  'pc: every amount says where it comes from': async () => during(await office(), async w => {
    const page = await w.open('acc.asset', '/items/M-000012?tab=มูลค่า', { device: 'pc' });
    for (const t of ['1,180,000.00 บาท', '940,000.00 บาท', '944,876.71 บาท', 'ลงบัญชีแล้ว · area 01 บัญชี', '31.12.2026', 'แผนสิ้นปี · area 01 บัญชี', '31.12.2027', '12.01.2027 05:00']) await see(page, t);
    await snap(page, 'pc-values');
    await page.goto(w.url + '/items/M-000101?tab=มูลค่า'); await see(page, '50 ชิ้นใช้ร่วมกัน'); await snap(page, 'pc-values-chairs');
    await page.goto(w.url + '/items/M-000101'); await see(page, '50 ชิ้นในเลขนี้'); await snap(page, 'pc-item-chairs');
  }),
  'pc: what waits is on the first page, a retired machine can only be read': async () => during(await office([
    `update ams_item set room = 'W-02' where item_id = 'M-000012'`,
    `insert into ams_conflict (item_id, field, ams_value, sap_value, found_at) values ('M-000012', 'room', 'W-02', 'W-01', '2027-01-12T05:00:00+07:00')`,
    `insert into ams_request (request_no, type, status, reason, to_plant, to_location, to_room, requested_by, requested_on, approved_by, approved_on)
     values ('RQ-2027-0002', 'ย้ายที่', 'รออนุมัติ', 'จัดสายงานใหม่', '1000', 'WELD', 'W-02', 'press.keeper', '2027-01-04', 'prod.head', '2027-01-05')`,
    `insert into ams_request_item values ('RQ-2027-0002', 'M-000007', null)`,
    `update ams_item set status = 'ตัดออกแล้ว' where item_id = 'M-000005'`, `update ams_sap_link set valid_to = '2027-01-11' where item_id = 'M-000005'`,
  ]), async w => {
    const page = await w.open('weld.keeper', '/', { device: 'pc' });
    await see(page, 'รับมอบของ'); await see(page, 'ตรวจข้อมูลที่ไม่ตรงกับ SAP'); await snap(page, 'pc-todo');
    await page.goto(w.url + '/items/M-000012'); await see(page, 'ห้อง ไม่ตรงกัน AMS คือ W-02 SAP คือ W-01'); await snap(page, 'pc-difference');
    await page.goto(w.url + '/items/M-000005'); await see(page, 'ตัดออกแล้ว ดูได้อย่างเดียว'); await snap(page, 'pc-retired');
    assert.equal(await page.getByText('แก้ข้อมูล').count(), 0); assert.equal(await page.locator('footer').count(), 0);
    const phone = await w.open('press.keeper', '/items/M-000007'); await see(phone, 'RQ-2027-0002'); await snap(phone, 'phone-in-request', { fullPage: true });
  }),
});
