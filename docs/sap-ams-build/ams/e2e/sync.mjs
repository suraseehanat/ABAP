// The pages about SAP, used by the administrator and by accounting, against the simulated SAP.
import assert from 'node:assert/strict';
import { mkdtempSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setNow } from '../server/clock.ts';
import { migrate, openDb } from '../server/db.ts';
import { seed } from '../story/seed.ts';
import { run, see, snap, tap, world } from './world.mjs';

/** The company of 11 January with AMS and SAP on another day. more: statements for the database of AMS. */
async function on(date, time, more = []) {
  const AMS_DATA = mkdtempSync(join(tmpdir(), 'ams-sync-')), db = await openDb('', AMS_DATA);
  await migrate(db);
  setNow('2027-01-11T08:00:00+07:00');
  await seed(db);
  for (const sql of more) await db.q(sql);
  await db.close();
  return world('', { env: { AMS_DATA, SAP_DAY: date, AMS_NOW: `${date}T${time}:00+07:00` } });
}
const during = async (w, test) => { try { await test(w); } finally { await w.stop(); } };
const button = (page, name) => page.getByRole('button', { name, exact: true });
const cell = (page, text) => page.locator('ui5-table-cell').filter({ hasText: text }).first();
/** Types into a UI5 input and leaves it, as a person does. */
const type = async (page, id, text) => { const input = page.locator(`#${id} input`); await input.fill(text); await input.blur(); };
const fits = async page => assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), 'wider than the screen: ' + page.url());

// a copy of last week with five assets SAP does not know
const LOST = [
  `insert into ams_sync_log (started_at, finished_at, mode, read_count, changed_count)
   values ('2027-01-14T22:00:00Z', '2027-01-14T22:00:20Z', 'master', 19, 0)`,
  ...[1, 2, 3, 4, 5].map(n => `
   insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description, apc, nbv, read_at)
   values ('1000', '00000029900${n}', '0000', '01', 'plan', '2027-12-31', '00002000', 'Test machine ${n}', 1000, 900,
           '2027-01-14T22:00:00Z')`)];

// five cost centers SAP does not know any more
const GONE = [1, 2, 3, 4, 5].map(n => `insert into ams_ref_cost_center
  values ('1000', '000000900${n}', '9999-12-31', '2017-01-01', 'Team ${n}', 'ใช้อยู่')`);
/** What the next click sends to the server. */
const sent = async (page, click) => {
  const post = page.waitForRequest(r => r.method() === 'POST' && r.url().endsWith('/api/sync'));
  await click();
  return (await post).postDataJSON();
};

await run({
  'PC: the first reading, then what has changed since': async () => during(await world('golive'), async w => {
    const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
    await see(page, 'ยังไม่เคยอ่านทะเบียนจาก SAP'); await snap(page, 'sync-empty');
    await button(page, 'อ่านใหม่ทั้งบริษัท').click();
    await see(page, 'ทะเบียนที่แสดงอยู่อ่านเมื่อ 11.01.2027'); await see(page, 'ทะเบียนทั้งบริษัท');
    await w.sim('day', { date: '2027-01-21' });
    await w.sim('change', { asset: '320015-0', from: '2027-01-11', fields: { holder_no: '10000074' } });
    await button(page, 'อ่านใหม่ทั้งบริษัท').click();
    await page.getByRole('link', { name: '4', exact: true }).waitFor(); await fits(page); await snap(page, 'sync-runs');
    await page.getByRole('link', { name: '4', exact: true }).click();
    await see(page, 'มาจาก 200015-0'); await see(page, 'ยังไม่มีของใน AMS ที่ใช้เลขนี้');
    assert.equal(await page.getByText('ราคาทุน', { exact: true }).count(), 0, 'no amounts for the administrator');
    await fits(page); await snap(page, 'events-admin');

    const accounting = await w.open('acc.asset', '/sap/events?kind=' + encodeURIComponent('ตัดออก'), { device: 'pc' });
    await see(accounting, '1 เรื่อง'); await see(accounting, '108,000.00'); await snap(accounting, 'events-accounting');
    await accounting.getByRole('link', { name: '200015-0' }).click(); await accounting.waitForURL('**/items/M-000047');
    await accounting.goto(w.url + '/sap/events?from=2027-03-01'); await see(accounting, 'ไม่มีอะไรเปลี่ยนใน SAP'); await snap(accounting, 'events-empty');
    await accounting.goto(w.url + '/sap/sync'); await see(accounting, 'รอบอ่าน');
    assert.equal(await button(accounting, 'อ่านใหม่ทั้งบริษัท').count(), 0, 'accounting may only look');
  }),
  'PC: SAP is down, then too many assets are missing': async () => during(await on('2027-01-21', '09:00', LOST), async w => {
    const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
    await see(page, 'เก่าเกินหนึ่งวันแล้ว');
    await w.sim('down', { on: true });
    await button(page, 'อ่านใหม่ทั้งบริษัท').click(); await see(page, 'SAP ไม่ตอบ ดูว่า SAP เปิดอยู่'); await snap(page, 'sync-down');
    await w.sim('down', { on: false });
    await button(page, 'อ่านใหม่ทั้งบริษัท').click(); await see(page, 'ทะเบียนหายพร้อมกันหลายใบ'); await snap(page, 'sync-gone');
    await button(page, 'ทะเบียนถูกลบจริง').click(); await see(page, 'กดอ่านต่อเมื่อทีม SAP ยืนยันแล้ว'); await snap(page, 'sync-gone-dialog');
    // only what the dialog has shown is confirmed: a sixth number would stop the next run again
    const shown = await page.locator('.sync-names').textContent();
    assert.equal(shown, '299001-0, 299002-0, 299003-0, 299004-0, 299005-0');
    const body = await sent(page, () => button(page, 'ลบจริง อ่านต่อ').click());
    assert.deepEqual(body, { missingIsTrue: shown.split(', ') });
    await see(page, 'ทะเบียนที่แสดงอยู่อ่านเมื่อ 21.01.2027');
    assert.equal(await button(page, 'ทะเบียนถูกลบจริง').count(), 0);
  }),
  'PC: accounting confirms December and January, with one wrong figure': async () => during(await on('2027-02-03', '14:30'), async w => {
    const page = await w.open('acc.asset', '/sap/values', { device: 'pc' });
    await see(page, 'จึงยังยืนยันงวดไม่ได้'); await snap(page, 'values-no-register');
    await (await w.as('ams.admin')).post('/sync');
    await page.waitForTimeout(1500); await page.reload();
    const confirm = async (period, amounts) => {
      await button(page, `ยืนยันงวด ${period}`).click();
      for (const [i, c] of ['00001100', '00002000', '00003100', '00003200', '00005000'].entries()) await type(page, `class-${c}`, amounts[i]);
    };
    await see(page, 'งวด 12/2026 ยังไม่ได้ยืนยัน'); await snap(page, 'values-empty');
    await confirm('12/2026', ['150,000', '129,000', '15,000', '1,000', '2,500']);
    await see(page, '297,500.00'); await button(page, 'ยืนยันและอ่านจาก SAP').click();
    await see(page, 'ยอดตรงทุกกลุ่ม'); await button(page, 'เผยแพร่').click(); await see(page, 'เผยแพร่แล้ว');
    await confirm('01/2027', ['150,000', '173,000', '40,000', '4,000', 'x']);
    assert.ok(await button(page, 'ยืนยันและอ่านจาก SAP').evaluate(b => (b.getRootNode().host ?? b).disabled), 'x is not an amount');
    await snap(page, 'values-form');
    await type(page, 'class-00005000', '2,500'); await button(page, 'ยืนยันและอ่านจาก SAP').click();
    await see(page, 'ยอดจาก SAP ไม่เท่ากับที่ยืนยัน'); await see(page, '-36,000.00'); await fits(page); await snap(page, 'values-different');
    await button(page, 'แก้ยอดที่ยืนยัน').click(); await type(page, 'class-00002000', '137,000');
    await see(page, '333,500.00'); await button(page, 'ยืนยันและอ่านจาก SAP').click();
    await see(page, 'ยอดตรงทุกกลุ่ม'); await snap(page, 'values-ready');
    await button(page, 'เผยแพร่').click(); await see(page, 'เผยแพร่แล้ว'); await see(page, 'งวดถัดไปคือ 02/2027'); await snap(page, 'values-published');
    const item = await (await w.as('acc.asset')).get('/items/M-000012/values');
    assert.equal(item.body.values.find(v => v.valueType === 'posted').nbv, '1160000.00');
  }),
  'PC: a new place from SAP gets a room and is opened': async () => during(await world('golive'), async w => {
    const page = await w.open('ams.admin', '/codes', { device: 'pc' });
    await see(page, 'ยังไม่เคยอ่านรหัสจาก SAP');
    await w.sim('put', { table: 'T499S', row: { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' } });
    await w.sim('put', { table: 'T499S', row: { werks: '1000', stand: 'WELD', ktext: 'Welding hall' } });
    await button(page, 'อ่านรหัสจาก SAP ใหม่').click();
    await see(page, 'มีที่ตั้งใหม่รอเปิดใช้ 1 รหัส'); await see(page, 'เปลี่ยนชื่อจาก Welding area เป็น Welding hall');
    await fits(page); await snap(page, 'codes', { fullPage: true });
    const auditor = await w.open('auditor', '/codes', { device: 'pc' });
    await see(auditor, 'Bangna yard'); await snap(auditor, 'codes-auditor');
    assert.equal(await auditor.locator('main ui5-button, footer').count(), 0, 'he looks, the administrator works');
    await page.getByRole('row').filter({ hasText: 'WH02' }).getByRole('button', { name: 'เพิ่มห้อง' }).click();
    await page.locator('#room input').fill('yard-01'); await button(page, 'เพิ่มห้อง').last().click();
    await cell(page, 'YARD-01').waitFor();
    await page.getByRole('row').filter({ hasText: 'WELD' }).getByRole('button', { name: 'เพิ่มห้อง' }).click();
    await page.locator('#room input').fill('W01'); await see(page, 'ชื่อคล้ายกับ W-01'); await snap(page, 'codes-similar');
    await button(page, 'ยกเลิก').click();
    await button(page, 'เปิดใช้').click(); await see(page, 'ไม่มีรหัสรอเปิดใช้');
    const places = await (await w.as('weld.keeper')).get('/places');
    assert.deepEqual(places.body.locations.find(l => l.location === 'WH02').rooms, ['YARD-01']);
  }),
  'PC: all that waits is counted, a new name is a sentence': async () => during(await world('january'), async w => {
    const put = (table, row) => w.sim('put', { table, row });
    const costCenter = async (kostl, datab, datbi, ktext) => {
      const key = { kokrs: '1000', kostl, datbi };
      await put('CSKS', { ...key, datab, bukrs: '1000' }); await put('CSKT', { ...key, spras: 'E', ktext });
    };
    await put('T499S', { werks: '1000', stand: 'WELD', ktext: 'Welding hall' });
    await costCenter('0000001050', '20170101', '99991231', 'Yard');
    // from 1 July 2027 the cost center 1030 has another name, so SAP has two rows of it
    await costCenter('0000001030', '20170101', '20270630', 'Warehouse Bangna');
    await costCenter('0000001030', '20270701', '99991231', 'Bangna logistics');
    const page = await w.open('ams.admin', '/codes', { device: 'pc' });
    await button(page, 'อ่านรหัสจาก SAP ใหม่').click();
    await see(page, 'มี cost center ใหม่รอเปิดใช้ 1 รหัส');
    await see(page, 'ที่ตั้ง WELD (1000) เปลี่ยนชื่อจาก Welding area เป็น Welding hall');
    await see(page, 'cost center 1030 เปลี่ยนชื่อจาก Warehouse Bangna'
      + ' เป็น Bangna logistics ตั้งแต่ 01.07.2027');
    await snap(page, 'codes-waiting');
    await put('T499S', { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' });
    await button(page, 'อ่านรหัสจาก SAP ใหม่').click();
    await see(page, 'มีที่ตั้งใหม่รอเปิดใช้ 1 รหัส และ cost center ใหม่รอเปิดใช้ 1 รหัส');
    await page.getByRole('row').filter({ hasText: 'WELD' }).getByRole('link').click();    // its things
    await page.waitForURL('**/items?plant=1000&location=WELD'); await see(page, '3 ชิ้น');
  }),
  'PC: many codes are really gone': async () => during(await on('2027-01-21', '09:00', GONE), async w => {
    const page = await w.open('ams.admin', '/codes', { device: 'pc' });
    await button(page, 'อ่านรหัสจาก SAP ใหม่').click(); await see(page, 'รหัสหายพร้อมกันหลายตัว');
    await snap(page, 'codes-gone');
    await button(page, 'รหัสถูกลบจริง').click(); await see(page, 'กดอ่านต่อเมื่อทีม SAP ยืนยันแล้ว');
    await page.waitForTimeout(400); await snap(page, 'codes-gone-dialog');
    const names = [1, 2, 3, 4, 5].map(n => `cost center 900${n} (1000)`);
    assert.equal(await page.locator('.sync-names').textContent(), names.join(', '));
    const body = await sent(page, () => button(page, 'ลบจริง อ่านต่อ').click());
    assert.deepEqual(body, { what: 'codes', missingIsTrue: names });
    await see(page, 'อ่านจาก SAP ล่าสุด 21.01.2027');
    assert.equal(await button(page, 'รหัสถูกลบจริง').count(), 0);
    await page.getByRole('row', { name: '9003' }).filter({ hasText: 'ปิดไม่ให้เลือก' }).waitFor();
  }),
  'PC: a book value without costs is shown': async () => during(await world('january'), async w => {
    const page = await w.open('acc.asset', '/', { device: 'pc' });
    await page.route('**/api/periods', async r => {
      const answer = await r.fetch(), json = await answer.json();
      json.periods[0].withoutCosts = ['200005-0'];
      await r.fulfill({ json });
    });
    await page.goto(w.url + '/sap/values');
    await see(page, 'มีมูลค่าสุทธิแต่ไม่มีราคาทุน'); await see(page, '200005-0');
    await snap(page, 'values-without-costs');
    await page.unrouteAll(); await page.reload(); await see(page, 'ค่าเสื่อมของงวด');
    assert.equal(await page.getByText('ไม่มีราคาทุน').count(), 0);
  }),
  // two administrators have the page open, and the second one does not see the room of the first
  'PC: a similar room that came in the meantime': async () => during(await world('january'), async w => {
    const page = await w.open('ams.admin', '/codes', { device: 'pc' }); await see(page, 'Bangna');
    const added = await (await w.as('ams.admin')).post('/rooms', { plant: '1100', location: 'WH01', room: 'B-20' });
    assert.equal(added.status, 200);
    await page.getByRole('row').filter({ hasText: 'WH01' }).getByRole('button', { name: 'เพิ่มห้อง' }).click();
    await page.locator('#room input').fill('B20'); await button(page, 'เพิ่มห้อง').last().click();
    await see(page, 'ชื่อคล้ายกับ B-20'); await see(page, 'ห้องที่มีแล้ว B-20');
    await snap(page, 'codes-similar-new');
    await button(page, 'คนละห้อง เพิ่มเลย').click();
    await cell(page, 'B-20, B20').waitFor();
  }),
  'phone: the same pages fold their tables and fit': async () => during(await on('2027-01-21', '09:00', LOST), async w => {
    const admin = await w.as('ams.admin');
    const settled = () => new Promise(ok => setTimeout(ok, 1500));
    await admin.post('/sync'); await settled();
    await admin.post('/sync', { missingIsTrue: [1, 2, 3, 4, 5].map(n => `29900${n}-0`) });
    await admin.post('/sync', { what: 'codes' }); await settled();
    const page = await w.open('ams.admin', '/sap/sync');
    for (const [path, text] of [['/sap/sync', 'รอบอ่าน'], ['/sap/events', 'เรื่อง'], ['/codes', 'WELD']]) {
      await page.goto(w.url + path); await see(page, text); await page.waitForTimeout(500); await fits(page);
      await snap(page, 'phone' + path.replaceAll('/', '-'), { fullPage: true });
    }
  }),
});
