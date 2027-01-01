// The queue to SAP on the PC of the administrator, and the differences on the phone of the keeper, against the simulated SAP.
// What happened before the pages are opened is played with the functions of the server, on one SAP for the whole test.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { mkdtempSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setNow } from '../server/clock.ts';
import { migrate, openDb } from '../server/db.ts';
import { changeItem } from '../server/items.ts';
import { sendRound } from '../server/jobs/sender.ts';
import { readAll } from '../server/jobs/sync.ts';
import { enqueue } from '../server/outbox.ts';
import { itemId, seed } from '../story/seed.ts';
import { run, see, snap, world } from './world.mjs';

const ROOT = join(import.meta.dirname, '..');
const startSap = day => new Promise((ok, no) => {
  const p = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0', SAP_DAY: day } });
  p.stdout.on('data', d => {
    const port = /simulated SAP on (\d+)/.exec(String(d))?.[1];
    if (port) ok([p, `http://127.0.0.1:${port}`]);
  });
  p.on('exit', () => no(new Error('the simulated SAP did not start')));
});
/** Plays what happened, starts AMS at the end of it, and tests its pages. */
async function after(day, time, play, test) {
  const [w, sap] = await alone(async () => {
    const [sap, SAP_URL] = await startSap(day), AMS_DATA = mkdtempSync(join(tmpdir(), 'ams-sender-'));
    const db = await openDb('', AMS_DATA);
    process.env.SAP_URL = SAP_URL;
    await migrate(db);
    setNow('2027-01-11T08:00:00+07:00'); await seed(db);
    await db.q('update ams_company set last_closed_year = 2026');
    const sim = async (what, body = {}) =>
      (await fetch(`${SAP_URL}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) })).json();
    const at = moment => setNow(`${moment}:00+07:00`);
    await play({
      db, sim, at,
      morning: async date => { await sim('day', { date }); at(`${date}T05:00`); assert.equal((await readAll(db)).error, null); },
      send: (n, kind, effectiveOn, payload) => enqueue(db, { kind, itemId: itemId(n), effectiveOn, payload }),
      round: async moment => { at(moment); return sendRound(db); },
    });
    await db.close();
    return [{ ...await world('', { sap: false, env: { AMS_DATA, SAP_URL, AMS_NOW: `${time}:00+07:00` } }), sim }, sap];
  });
  try { await test(w); } finally { await w.stop(); sap.removeAllListeners('exit'); sap.kill(); }
}
let before = Promise.resolve();                       // this program has one clock and one SAP_URL, so one after the other
const alone = work => { const mine = before.then(work); before = mine.catch(() => { }); return mine; };

const button = (page, name) => page.locator('.page, ui5-dialog').getByRole('button', { name, exact: true });
const answer = (page, name) => page.locator('ui5-dialog').getByRole('button', { name, exact: true });
const choose = (page, name) => page.getByRole('radio', { name }).click();
/** Types into a UI5 field and leaves it, as a person does. */
const type = async (page, id, text) => { const input = page.locator(`#${id} input`); await input.fill(text);
await input.blur(); };
const cell = (page, text) => page.locator('ui5-table-cell').filter({ hasText: text }).first();
const fits = async page => assert.ok(
  await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), 'wider than the screen: ' + page.url());
/** The whole page in one picture. The phone gets longer for it, so that the bar at the bottom does not lie on the text. */
const all = async (page, name) => {
  const was = page.viewportSize(), height = await page.evaluate(() => document.querySelector('.page').scrollHeight + 44);
  await page.setViewportSize({ ...was, height: Math.max(was.height, height) });
  await snap(page, name);
  await page.setViewportSize(was);
};
const MOVE = 'ย้ายและส่งมอบ', TAG = 'เลขป้ายและ serial number', COUNT = 'ผลตรวจนับ';

/** The afternoon after a count was closed: one asset is open in AS02, one field is closed, the others are done. */
async function countSent({ db, sim, at, morning, send, round }) {
  await morning('2027-12-01');
  at('2027-12-01T15:00');
  await changeItem(db, itemId(12), { room: 'W-02' }, 'weld.keeper');
  await send(12, MOVE, '2027-11-25', { location: 'WELD', room: 'W-02' });
  for (const [n, day] of [[7, 25], [8, 25], [9, 25], [12, 25], [30, 26], [45, 29], [101, 26]])
    await send(n, COUNT, `2027-11-${day}`, { counted_on: `2027-11-${day}`, count_note: 'CR-2027-01' });
  await sim('lock', { asset: '200009-0', user: 'AAUSER01' });
  assert.deepEqual(await round('2027-12-01T15:15'), { roundId: 1, sent: 6, waiting: 1, refused: 1 });
}
/** 1 March 2027: somebody has typed W-01 over W-02 in SAP. The next morning AMS asks. */
async function typedOver({ db, sim, at, morning, send, round }) {
  await morning('2027-02-15');
  at('2027-02-15T15:05');
  await changeItem(db, itemId(12), { room: 'W-02' }, 'weld.keeper');
  await db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on, approved_by, approved_on)
              values ('RQ-2027-0015', 'ย้ายที่', 'เสร็จ', 'จัดผังใหม่', 'weld.keeper', '2027-02-11', 'prod.head', '2027-02-12')`);
  await db.q(`insert into ams_move (item_id, from_plant, from_location, from_room, to_plant, to_location, to_room,
                                    moved_on, recorded_at, request_no)
              values ('M-000012', '1000', 'WELD', 'W-01', '1000', 'WELD', 'W-02',
                      '2027-02-15', '2027-02-15T15:05:00+07:00', 'RQ-2027-0015')`);
  await send(12, MOVE, '2027-02-15', { location: 'WELD', room: 'W-02' });
  await round('2027-02-15T15:15');
  await morning('2027-03-01');
  await sim('change', { asset: '200012-0', from: '2027-02-15', fields: { room: 'W-01' } });
  await sim('change', { asset: '320015-0', from: '2027-03-01', fields: { holder_no: '10000074' } });
  await sim('change', { asset: '200005-0', from: '2027-03-01', fields: { serial_no: 'MG-2212-141', tag_no: 'TC-MC-0099' } });
  await morning('2027-03-02');
}

await run({
  'PC: the queue after a count, one refused message and its repair': () =>
    after('2027-12-01', '2027-12-01T15:16', countSent, async w => {
    const page = await w.open('ams.admin', '/sap/outbox', { device: 'pc' });
    await see(page, 'SAP ไม่รับ 1 · รอส่ง 1 · ส่งแล้ว 6'); await see(page, 'รอบต่อไป 15:30');
    await see(page, 'มีคนเปิดทะเบียนใบนี้ค้างไว้ใน SAP'); await fits(page); await snap(page, 'queue');
    await page.getByRole('link', { name: 'เก้าอี้สำนักงาน 50 ชิ้น' }).click();
    await see(page, 'ให้ทีม config เปิดช่องก่อน'); await see(page, 'According to screen layout 5000');
    await see(page, 'AMS ไม่ได้อ่านช่องนี้');
    await fits(page); await snap(page, 'message-refused');
    await button(page, 'ส่งซ้ำ').click(); await see(page, 'ระบบจะส่งเองในรอบถัดไป'); await see(page, 'ส่งไป 0 ครั้ง');
    await button(page, 'ยกเลิกรายการ').click(); await see(page, 'SAP จะไม่ได้วันที่นับของรอบนี้');
    await snap(page, 'message-cancel');
    await page.locator('#why textarea').fill('บัญชีใส่วันที่เองใน AS02'); await answer(page, 'ยกเลิกรายการ').click();
    await see(page, 'ยกเลิกแล้ว บัญชีใส่วันที่เองใน AS02'); assert.equal(await button(page, 'ส่งซ้ำ').count(), 0);
    await button(page, 'กลับ').click(); await see(page, 'SAP ไม่รับ 0');

    const accounting = await w.open('acc.asset', '/sap/outbox?status=' + encodeURIComponent('รอส่ง'), { device: 'pc' });
    await see(accounting, 'รายการ (1)'); assert.equal(await button(accounting, 'เพิ่มช่วงงดส่ง').count(), 0);
    await accounting.getByRole('link', { name: 'เครื่องพับเหล็ก 100 ตัน' }).click();
    await see(accounting, 'AAUSER01');
    assert.equal(await button(accounting, 'ยกเลิกรายการ').count(), 0, 'accounting may only look');
    await accounting.goto(w.url + '/sap/outbox/999'); await see(accounting, 'ไม่พบรายการนี้');
    await accounting.goto(w.url + '/sap/outbox'); await see(accounting, 'รายการ (8)');
    await type(accounting, 'from', '26.11.2027'); await see(accounting, 'รายการ (3)'); await see(accounting, 'ส่งแล้ว 2');
    await type(accounting, 'from', '02.12.2027'); await see(accounting, 'ไม่มีรายการตามที่เลือก');
  }),
  'PC: a freeze is planned, the year is closed, an old move gets a new day': () => after('2027-12-28', '2028-01-15T09:00', async p => {
    await p.morning('2027-12-28'); await p.round('2027-12-28T17:45');
    await changeItem(p.db, itemId(7), { room: 'P-02' }, 'press.keeper');
    await p.send(7, MOVE, '2027-12-30', { location: 'PRESS', room: 'P-02' });
  }, async w => {
    const page = await w.open('ams.admin', '/sap/outbox', { device: 'pc' });
    await see(page, 'ตัวส่งหยุดอยู่ รอบล่าสุดคือ 28.12.2027 17:45'); await cell(page, 'เกิน 1 ชั่วโมง').waitFor();
    await snap(page, 'queue-stands-still');
    await button(page, 'เพิ่มช่วงงดส่ง').click();
    await page.locator('#reason').click(); await page.getByRole('option', { name: 'ปิดปี' }).click();
    await type(page, 'starts', '14.01.2028 18:00'); await snap(page, 'freeze-add');
    await answer(page, 'งดส่ง').click();
    await see(page, 'งดส่งตั้งแต่ 14.01.2028 18:00 เพราะ ปิดปี'); await fits(page); await snap(page, 'freeze-open');
    await button(page, 'ปลดงดส่ง').click(); await page.getByRole('checkbox', { name: 'บัญชีปิดปี 2027 แล้ว' }).click();
    await snap(page, 'freeze-release');
    await answer(page, 'ปลดงดส่ง').click(); await see(page, 'ตอนนี้ไม่มีช่วงงดส่ง'); await see(page, 'โดยผู้ดูแลระบบ AMS');
  }),
  'PC: a move into a closed year needs another day': () => after('2027-02-15', '2027-02-15T09:20', async p => {
    await p.morning('2027-02-15');
    await changeItem(p.db, itemId(7), { room: 'P-02' }, 'press.keeper');
    await p.send(7, MOVE, '2026-12-31', { location: 'PRESS', room: 'P-02' });
    await p.round('2027-02-15T09:15');
  }, async w => {
    const page = await w.open('ams.admin', '/sap/outbox/1', { device: 'pc' });
    await see(page, 'วันที่มีผลอยู่ในปีที่ปิดแล้ว'); await see(page, 'P-01'); await snap(page, 'message-closed-year');
    await button(page, 'ส่งใหม่ด้วยวันที่อื่น').click(); await see(page, 'วันที่ย้ายจริงใน AMS ไม่เปลี่ยน');
    assert.equal(await page.locator('#on input').inputValue(), '01.01.2027'); await snap(page, 'message-anew');
    await type(page, 'on', '31.12.2026'); await answer(page, 'สร้างรายการใหม่').click();
    await see(page, 'ต้องอยู่ในปีที่ยังเปิด');
    await type(page, 'on', '04.01.2027'); await answer(page, 'สร้างรายการใหม่').click();
    await page.waitForURL('**/sap/outbox/2'); await see(page, '04.01.2027'); await see(page, 'ยังไม่ได้ส่ง');
    await w.sim('down', { on: true }); await page.reload();
    await see(page, 'SAP ไม่ตอบ ค่าทางขวาอ่านไว้เมื่อ 15.02.2027 05:00'); await snap(page, 'message-sap-down');
  }),
  'PC: a value that was changed after SAP had saved it': () =>
    after('2027-02-15', '2027-02-15T15:46', async p => {
    await p.morning('2027-02-15');
    await changeItem(p.db, itemId(12), { room: 'W-02' }, 'weld.keeper');
    await p.send(12, MOVE, '2027-02-15', { location: 'WELD', room: 'W-02' });
    await p.round('2027-02-15T15:15');
  }, async w => {
    const page = await w.open('ams.admin', '/sap/outbox/1', { device: 'pc' });
    await cell(page, 'W-02').waitFor(); await see(page, 'อ่านซ้ำแล้วค่าตรงกับที่ส่ง');
    await w.sim('change', { asset: '200012-0', from: '2027-02-15', fields: { room: 'W-01' } });
    await page.reload();
    await see(page, 'แต่หลังจากนั้นค่าถูกแก้อีก'); await cell(page, 'W-01').waitFor();
    await snap(page, 'message-changed-after');
    assert.equal(await page.getByText('อ่านซ้ำแล้วค่าตรงกับที่ส่ง').count(), 0);
    await w.sim('right', { object: 'A_S_ANLKL', on: false, asset_class: '00002000' });
    await page.reload();
    await see(page, 'AMS ไม่มีสิทธิ์อ่านทะเบียนนี้'); await snap(page, 'message-no-right');
    await see(page, 'ค่าทางขวาอ่านไว้เมื่อ 15.02.2027 15:15');
    assert.equal(await page.getByText('SAP ไม่ตอบ').count(), 0, 'SAP did answer: it refused');
  }),
  'PC: accounting corrects a newer interval while the page is open, then the same message goes again': () =>
    after('2027-02-15', '2027-02-15T15:46', async p => {
    await p.morning('2027-02-15');
    await p.sim('change', { asset: '200012-0', from: '2027-03-01', fields: { room: 'W-03' } });
    await changeItem(p.db, itemId(12), { room: 'W-02' }, 'weld.keeper');
    await p.send(12, MOVE, '2027-02-15', { location: 'WELD', room: 'W-02' });
    await p.round('2027-02-15T15:15');
  }, async w => {
    const page = await w.open('ams.admin', '/sap/outbox/1', { device: 'pc' });
    await see(page, 'ให้บัญชีแก้ทุกช่วงตั้งแต่วันที่มีผลใน AS02'); await cell(page, 'W-01').waitFor();
    assert.equal(await button(page, 'ส่งใหม่ด้วยวันที่อื่น').count(), 0, 'another day would not help');
    await snap(page, 'message-newer');
    for (const from of ['2027-02-15', '2027-03-01'])
      await w.sim('change', { asset: '200012-0', from, fields: { room: 'W-02' } });
    await button(page, 'ส่งซ้ำ').click(); await see(page, 'ส่งไป 0 ครั้ง');
    await cell(page, 'W-01').waitFor({ state: 'detached' });          // what SAP has now, asked again
  }),
  'PC: a number SAP knows from another change gets a new one, with the same day': () =>
    after('2027-02-15', '2027-02-15T15:16', async p => {
    await p.morning('2027-02-15');
    await changeItem(p.db, itemId(12), { room: 'W-02' }, 'weld.keeper');
    await p.send(12, MOVE, '2027-02-15', { location: 'WELD', room: 'W-02' });
    await p.round('2027-02-15T15:15');
    // AMS was restored from an old copy and gives the number 1 again
    await p.db.q('delete from ams_outbox');
    await p.db.q('alter sequence ams_outbox_message_id_seq restart');
    await p.send(5, MOVE, '2027-02-11', { location: 'WELD', room: 'W-02' });
    await p.round('2027-02-15T15:30');
  }, async w => {
    const page = await w.open('ams.admin', '/sap/outbox/1', { device: 'pc' });
    await see(page, 'เลขรายการนี้เคยใช้กับการแก้ครั้งอื่นแล้ว');
    assert.equal(await button(page, 'ส่งใหม่ด้วยวันที่อื่น').count(), 0);
    await button(page, 'ส่งใหม่ด้วยเลขใหม่').click(); await see(page, 'วันที่มีผลเดิม 11.02.2027');
    assert.equal(await page.locator('#on').count(), 0, 'there is no day to choose');
    await snap(page, 'message-new-number');
    await answer(page, 'สร้างรายการใหม่').click();
    await page.waitForURL('**/sap/outbox/2'); await see(page, '11.02.2027'); await see(page, 'ยังไม่ได้ส่ง');
  }),
  'phone: the keeper looks at the machine, scans, and decides that AMS is right': () =>
    after('2027-02-15', '2027-03-02T09:20', typedOver, async w => {
    const page = await w.open('weld.keeper', '/', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด 35 kVA' });
    await page.getByText('ตรวจข้อมูลที่ไม่ตรงกับ SAP').click();
    await see(page, 'รอคุณ 3 เรื่อง'); await fits(page); await all(page, 'phone-list');
    await page.getByText('ที่ตั้งของเครื่องเชื่อมจุด 35 kVA').click();
    await see(page, 'มีคนแก้ใน SAP เดิมเป็น W-02'); await see(page, 'RQ-2027-0015'); await snap(page, 'phone-ask');
    assert.equal(await button(page, 'AMS ถูก ส่งเข้า SAP').count(), 0, 'nobody decides before somebody has looked');
    await choose(page, 'อยู่ที่อื่น'); await see(page, 'เปิดคำขอย้าย'); await all(page, 'phone-other-place');
    await choose(page, 'อยู่ที่ WELD / W-02'); await all(page, 'phone-chosen');
    await page.locator('#tag input').fill('TC-MC-0005'); await button(page, 'ตรวจ').click();
    await see(page, 'ป้ายนี้เป็นของชิ้นอื่น'); await snap(page, 'phone-wrong-tag');
    await button(page, 'สแกนป้าย').click();
    await see(page, 'ผลที่ไปดูมา', 15000); await see(page, 'ตรงกับ AMS'); await fits(page); await all(page, 'phone-seen');
    await page.locator('input[type=file]').setInputFiles(
      { name: 'x.png', mimeType: 'image/png', buffer: await page.screenshot() });
    await page.locator('.differ-photos img').waitFor(); await all(page, 'phone-photo');
    await button(page, 'AMS ถูก ส่งเข้า SAP').click();
    await see(page, 'ตัดสินว่า AMS ถูก ระบบจะส่งเข้า SAP ในรอบถัดไป'); await all(page, 'phone-decided');
    await button(page, 'กลับ').click(); await see(page, 'รอคุณ 2 เรื่อง'); await see(page, 'ตัดสินแล้ว');
    await all(page, 'phone-list-after');
    const [message] = (await (await w.as('ams.admin')).get('/outbox?status=' + encodeURIComponent('รอส่ง'))).body.rows;
    assert.deepEqual([message.effectiveOn, message.payload], ['2027-02-15', { location: 'WELD', room: 'W-02' }]);
  }),
  'phone: a label and a serial number are read from the machine': () =>
    after('2027-02-15', '2027-03-02T09:40', typedOver, async w => {
    const page = await w.open('weld.keeper', '/conflicts');
    await page.getByText('Serial number ของชุดเชื่อม MIG').click();
    await page.locator('#serial input').fill('MG-2212-999'); await button(page, 'บันทึกที่เห็น').click();
    await see(page, 'ไม่ตรงทั้งสองระบบ แก้ serial number'); await all(page, 'phone-serial-neither');
    await button(page, 'ไปดูอีกครั้ง').click(); await page.locator('#serial input').fill('mg-2212-141');
    await button(page, 'บันทึกที่เห็น').click();
    await button(page, 'SAP ถูก แก้ serial number ใน AMS').click(); await see(page, 'สองระบบตรงกันแล้ว');
    await all(page, 'phone-serial-done');
    assert.equal((await (await w.as('weld.keeper')).get('/items/M-000005')).body.serialNo, 'MG-2212-141');
    await page.goto(w.url + '/conflicts'); await page.getByText('เลขป้ายของชุดเชื่อม MIG').click();
    await page.locator('#tag input').fill('TC-MC-0005'); await button(page, 'ตรวจ').click(); await see(page, 'ตรงกับ AMS');
    await all(page, 'phone-tag');
  }),
  'phone: the head decides who holds a laptop, others only read': () =>
    after('2027-02-15', '2027-03-02T10:00', typedOver, async w => {
    const page = await w.open('office.head', '/conflicts');
    await page.getByText('ผู้ถือครองของโน้ตบุ๊ก').click(); await see(page, 'ดูใบส่งมอบล่าสุด');
    await choose(page, '10000074 ตาม SAP'); await fits(page); await all(page, 'phone-holder');
    await w.sim('down', { on: true }); await button(page, 'SAP ถูก แก้ผู้ถือครองใน AMS').click(); await see(page, 'SAP ไม่ตอบ');
    await w.sim('down', { on: false }); await button(page, 'SAP ถูก แก้ผู้ถือครองใน AMS').click();
    await see(page, 'สองระบบตรงกันแล้ว');
    const accounting = await w.open('acc.asset', '/conflicts');
    await see(accounting, 'รอคนอื่นหรือรอ SAP 4 เรื่อง'); await all(accounting, 'phone-list-accounting');
    await accounting.getByText('ที่ตั้งของเครื่องเชื่อมจุด').click(); await see(accounting, 'รอผู้ดูแลพื้นที่ WELD ไปดูของ');
    assert.equal(await accounting.locator('ui5-radio-button').count(), 0);
    const press = await w.open('press.keeper', '/conflicts'); await see(press, 'ไม่มีเรื่องที่ต้องตรวจ');
    await snap(press, 'phone-empty');
  }),
  'phone: the queue folds its table': () => after('2027-12-01', '2027-12-01T15:16', countSent, async w => {
    const page = await w.open('ams.admin', '/sap/outbox');
    await cell(page, 'เก้าอี้สำนักงาน').waitFor(); await page.waitForTimeout(400); await fits(page);
    await all(page, 'phone-queue');
    await page.getByRole('link', { name: 'เก้าอี้สำนักงาน 50 ชิ้น' }).click(); await see(page, 'ข้อความเต็ม');
    await fits(page); await all(page, 'phone-message');
  }),
});
