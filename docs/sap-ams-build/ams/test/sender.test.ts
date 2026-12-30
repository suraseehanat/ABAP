// The queue to SAP: what is sent and when, what every answer
// leads to, and what the administrator can do about it.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, afterEach, before, test } from 'node:test';
import { setNow } from '../server/clock.ts';
import { freeze } from '../server/freezes.ts';
import { changeItem } from '../server/items.ts';
import { tick } from '../server/jobs/scheduler.ts';
import { sendRound } from '../server/jobs/sender.ts';
import { readAll } from '../server/jobs/sync.ts';
import { enqueue, type Kind } from '../server/outbox.ts';
import { routes } from '../server/routes/outbox.ts';
import { sap } from '../server/sap/index.ts';
import { meaningOf } from '../shared/sap-messages.ts';
import { itemId } from '../story/seed.ts';
import { world } from './world.ts';

const MOVE: Kind = 'ย้ายและส่งมอบ', TAG: Kind = 'เลขป้ายและ serial number', COUNT: Kind = 'ผลตรวจนับ';
let sapProcess: ChildProcess, sapUrl: string, w: Awaited<ReturnType<typeof world>>;
const sim = async (what: string, body: object = {}): Promise<any> => {
  const r = await fetch(`${sapUrl}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) }), answer = await r.json();
  assert.equal(r.status, 200, JSON.stringify(answer));
  return answer;
};
before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'],
    { cwd: join(import.meta.dirname, '..'), env: { ...process.env, SAP_PORT: '0', SAP_DAY: '2027-02-15' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  process.env.SAP_URL = sapUrl = `http://127.0.0.1:${port}`;
  w = await world(routes, '2027-02-15T05:00:00+07:00');
  await w.db.q('update ams_company set last_closed_year = 2026');
  await readAll(w.db);
});
after(async () => { sapProcess.removeAllListeners('exit'); sapProcess.kill(); await w.stop(); });
/** Every test leaves an empty queue behind, whatever it was about. */
afterEach(async () => {
  await w.db.q(`update ams_outbox set status = 'ยกเลิก' where status in ('รอส่ง', 'SAP ไม่รับ')`);
  await w.db.q(`update ams_freeze set released_at = starts_at, released_by = 'test' where released_at is null`);
});

/** Something has changed in AMS, and SAP has to hear about it. */
async function send(n: number, effectiveOn: string, payload: Record<string, string | null>, kind = MOVE): Promise<number> {
  if (kind !== COUNT) await changeItem(w.db, itemId(n), payload, 'test');
  return (await enqueue(w.db, { kind, itemId: itemId(n), effectiveOn, payload }))!;
}
/** The sender at a moment of the day: how many were sent, wait, were refused. */
const round = async (at: string) => {
  setNow(`${at}:00+07:00`);
  const { sent, waiting, refused } = await sendRound(w.db);
  return [sent, waiting, refused];
};
const message = (id: number) => w.db.one('select * from ams_outbox where message_id = $1', [id]) as Promise<Record<string, any>>;
const state = async (id: number) => { const m = await message(id); return [m.status, m.tries, m.sap_msg_id, m.sap_msg_no]; };
const intervals = async (asset: string) => ((await sim('state', { asset })).anlz as any[])
  .map(r => [r.adatu, r.stort.trim(), r.raumn.trim()]).sort();

test('15.02.2027: locked at 15:15, the answer lost at 15:30, done at 15:45 with three tries', async () => {
  setNow('2027-02-15T15:05:00+07:00');
  const id = await send(12, '2027-02-15', { location: 'WELD', room: 'W-02' });
  await sim('lock', { asset: '200012-0', user: 'AAUSER01' });
  assert.deepEqual(await round('2027-02-15T15:15'), [0, 1, 0]);
  assert.deepEqual(await state(id), ['รอส่ง', 1, 'AA', '003']);
  assert.match((await message(id)).last_error, /being processed by user AAUSER01/);
  await sim('unlock', { asset: '200012-0' });

  await sim('lose-answer');
  assert.deepEqual(await round('2027-02-15T15:30'), [0, 1, 0]);
  assert.deepEqual(await state(id), ['รอส่ง', 2, null, null]);
  assert.match((await message(id)).last_error, /^no_answer: ECONNRESET/);
  assert.equal((await intervals('200012-0')).length, 2, 'SAP has it, AMS does not know yet');

  assert.deepEqual(await round('2027-02-15T15:45'), [1, 0, 0]);
  assert.deepEqual(await state(id), ['ส่งแล้ว', 3, null, null]);
  assert.equal((await message(id)).last_error, null);
  assert.deepEqual(await intervals('200012-0'), [['19000101', 'WELD', 'W-01'], ['20270215', 'WELD', 'W-02']]);
  const copy = await w.db.one(`select room from ams_sap_asset where asset_no = '000000200012' order by value_date desc limit 1`);
  assert.equal(copy!.room, 'W-02', 'the screens know it at once');
  assert.deepEqual(await round('2027-02-15T16:00'), [0, 0, 0]);
});

test('a message is tried once in a round, and by one sender only', async () => {
  setNow('2027-02-16T09:00:00+07:00');
  await sim('lock', { asset: '200007-0', user: 'AAUSER01' });
  const id = await send(7, '2027-02-16', { location: 'PRESS', room: 'P-02' });
  const other = await send(8, '2027-02-16', { location: 'PRESS', room: 'P-01' });
  setNow('2027-02-16T09:15:00+07:00');
  const [a, b] = await Promise.all([sendRound(w.db), sendRound(w.db)]);         // AMS runs twice by mistake
  assert.equal(a.sent + b.sent, 1); assert.equal(a.waiting + b.waiting, 1);
  assert.deepEqual([(await message(id)).tries, (await message(other)).tries], [1, 1]);
  await sim('unlock', { asset: '200007-0' });
});

test('messages of one number keep their order, others go past them', async () => {
  setNow('2027-02-17T09:00:00+07:00');
  await sim('change', { asset: '200009-0', from: '2027-02-01', fields: { plant: '1100' } });      // there is no PRESS in 1100
  const first = await send(9, '2027-02-17', { location: 'PRESS', room: 'P-01' });
  const second = await send(9, '2027-02-17', { serial_no: 'PB100-2312-010' }, TAG);
  const other = await send(5, '2027-02-17', { room: 'W-02' });
  assert.deepEqual(await round('2027-02-17T09:15'), [1, 0, 1]);
  assert.deepEqual([await state(first), await state(second), (await message(other)).status],
    [['SAP ไม่รับ', 1, '00', '058'], ['รอส่ง', 0, null, null], 'ส่งแล้ว']);
  const admin = await w.as('ams.admin'), list = (await admin.get('/outbox')).body;
  assert.deepEqual(list.rows.slice(0, 2).map((r: any) => [r.messageId, r.waitsFor]), [[first, null], [second, first]]);
  assert.equal((await admin.post(`/outbox/${first}/cancel`, { reason: 'บัญชีแก้ plant ใน SAP เอง' })).status, 200);
  assert.deepEqual(await round('2027-02-17T09:30'), [1, 0, 0]);
  assert.equal((await message(second)).status, 'ส่งแล้ว');
});

test('what takes effect tomorrow waits, and does not hold up what is due today', async () => {
  setNow('2027-02-18T09:00:00+07:00');
  const later = await send(6, '2027-02-19', { room: 'P-02' });
  const today = await send(6, '2027-02-18', { serial_no: 'DP-2306-021' }, TAG);
  assert.deepEqual(await round('2027-02-18T09:15'), [1, 0, 0]);
  assert.deepEqual([await state(later), (await message(today)).status], [['รอส่ง', 0, null, null], 'ส่งแล้ว']);
  assert.equal((await (await w.as('ams.admin')).get(`/outbox/${later}`)).body.heldBy, 'day');
  assert.deepEqual(await round('2027-02-19T00:15'), [1, 0, 0]);
});

test('open in AS02 for two hours: after eight rounds a person has to call', async () => {
  setNow('2027-02-20T07:55:00+07:00');
  const id = await send(7, '2027-02-20', { room: 'P-02' });
  await sim('lock', { asset: '200007-0', user: 'AAUSER01' });
  for (let i = 0; i < 7; i++) {
    setNow(new Date(Date.parse('2027-02-20T08:00:00+07:00') + i * 15 * 60_000).toISOString());
    await sendRound(w.db);
  }
  assert.deepEqual(await state(id), ['รอส่ง', 7, 'AA', '003']);
  await round('2027-02-20T09:45');
  assert.deepEqual(await state(id), ['SAP ไม่รับ', 8, 'AA', '003']);
  assert.deepEqual(await round('2027-02-20T10:00'), [0, 0, 0], 'nobody tries by himself any more');
  await sim('unlock', { asset: '200007-0' });
  const admin = await w.as('ams.admin');
  assert.equal((await admin.post(`/outbox/${id}/retry`)).body.messageId, id);
  assert.equal((await admin.post(`/outbox/${id}/retry`)).status, 200, 'pressed twice');
  assert.deepEqual(await state(id), ['รอส่ง', 0, 'AA', '003']);
  assert.deepEqual(await round('2027-02-20T10:01'), [1, 0, 0], 'the next round takes it, however soon it comes');
  const trail = await w.db.q(
    `select old_value, new_value, changed_by from ams_audit where table_name = 'ams_outbox' and row_key = $1`, [String(id)]);
  assert.deepEqual(trail, [{ old_value: 'SAP ไม่รับ', new_value: 'รอส่ง', changed_by: 'ams.admin' }]);
});

test('SAP is down: every message stays, the round gives up after three, and nothing counts against the message', async () => {
  setNow('2027-02-22T09:00:00+07:00');
  const ids = [];
  for (const n of [5, 6, 7, 8]) ids.push(await send(n, '2027-02-22', { serial_no: `X-${n}` }, TAG));
  await sim('down', { on: true });
  assert.deepEqual(await round('2027-02-22T09:15'), [0, 3, 0]);
  assert.deepEqual((await Promise.all(ids.map(message))).map(m => m.tries), [1, 1, 1, 0]);
  await sim('down', { on: false });
  process.env.SAP_URL = 'http://127.0.0.1:9';         // nothing listens there: no use in trying the second one
  assert.deepEqual(await round('2027-02-22T09:30'), [0, 1, 0]);
  assert.match((await message(ids[3])).last_error, /^no_answer: ECONNREFUSED/, 'the one that had no try yet comes first');
  process.env.SAP_URL = sapUrl;
  assert.deepEqual(await round('2027-02-22T11:00'), [4, 0, 0]);
});

test('a freeze stops everything without counting a try, until a person releases it', async () => {
  setNow('2027-02-23T17:00:00+07:00');
  let admin = await w.as('ams.admin'), accounting = await w.as('acc.asset');
  const id = await send(8, '2027-02-23', { room: 'P-02' });
  assert.equal((await accounting.post('/freezes', { reason: 'รันค่าเสื่อม' })).body.error, 'no_right');
  assert.equal((await admin.post('/freezes', { reason: 'พักเที่ยง' })).body.error, 'freeze_reason');
  await admin.post('/freezes', { reason: 'รันค่าเสื่อม', startsAt: '2027-02-23T19:00:00+07:00' });
  assert.equal((await admin.post('/freezes', { reason: 'รันค่าเสื่อม' })).body.error, 'freeze_open');
  assert.deepEqual(await round('2027-02-23T19:15'), [0, 0, 0]);
  const page = (await accounting.get('/outbox')).body, [f] = page.freezes;
  assert.deepEqual([f.active, f.reason, f.closes], [true, 'รันค่าเสื่อม', null]);
  assert.deepEqual([page.rows[0].heldBy, page.rows[0].late], ['freeze', false], 'it waits on purpose');
  assert.deepEqual(await round('2027-02-24T09:00'), [0, 0, 0], 'the clock does not release it');
  admin = await w.as('ams.admin'); accounting = await w.as('acc.asset');
  assert.deepEqual(await state(id), ['รอส่ง', 0, null, null]);
  assert.equal((await admin.post(`/freezes/${f.freezeId}/release`)).status, 200);
  assert.equal((await admin.post(`/freezes/${f.freezeId}/release`)).status, 200, 'pressed twice');
  assert.deepEqual(await round('2027-02-24T09:15'), [1, 0, 0]);
  const released = (await accounting.get('/freezes')).body.find((x: any) => x.freezeId === f.freezeId);
  assert.equal(released.releasedBy, 'ผู้ดูแลระบบ AMS');
});

test('the queue can also wait because SAP stands still or AMS has just begun', async () => {
  const admin = await w.as('ams.admin');
  for (const reason of ['SAP หยุดหรือย้ายโปรแกรม', 'ช่วงเปิดใช้ AMS'])
    assert.equal((await admin.post('/freezes', { reason })).status, 200, reason);
});
test('two senders that meet the same trouble write one freeze', async () => {
  await Promise.all([freeze(w.db, 'x'), freeze(w.db, 'x')]);
  assert.equal((await w.db.q(`select 1 from ams_freeze where reason = 'x'`)).length, 1);
});
test('a move into a closed year goes to accounting without being sent, a new day keeps the order', async () => {
  setNow('2027-02-25T09:00:00+07:00');
  const admin = await w.as('ams.admin');
  await w.db.q('update ams_company set last_closed_year = 2025');
  const old = await send(31, '2026-12-31', { location: 'WELD', room: null });
  const newer = await send(31, '2027-02-20', { location: 'PRESS', room: null });
  const tag = await send(30, '2026-12-31', { serial_no: 'CAR-1' }, TAG);
  await admin.post('/freezes', { reason: 'ปิดปี' });
  const f = (await admin.get('/freezes')).body[0];
  assert.equal(f.closes, 2026);
  assert.equal((await admin.post(`/freezes/${f.freezeId}/release`, { closedYear: 2027 })).body.error, 'freeze_year');
  assert.equal((await admin.post(`/freezes/${f.freezeId}/release`, { closedYear: 2026 })).status, 200);
  await admin.post('/freezes', { reason: 'ปิดปี' });
  const second = (await admin.get('/freezes')).body[0];
  assert.equal(second.closes, null, '2027 is not over yet');
  const wrong = await admin.post(`/freezes/${second.freezeId}/release`, { closedYear: 2027 });
  assert.equal(wrong.body.error, 'freeze_year');
  assert.equal((await admin.post(`/freezes/${second.freezeId}/release`)).status, 200);

  assert.deepEqual(await round('2027-02-25T09:15'), [1, 0, 1], 'a label has no day in SAP, so it may go');
  const refused = await message(old);
  assert.deepEqual([refused.status, refused.last_error, refused.tries], ['SAP ไม่รับ', 'closed_year', 0]);
  assert.equal((await message(tag)).status, 'ส่งแล้ว');
  assert.equal((await message(newer)).tries, 0, 'the newer move waits behind it');
  const page = (await admin.get(`/outbox/${old}`)).body;
  assert.deepEqual([page.openFrom, page.itemName, page.mayAct], ['2027-01-01', 'รถยก 2.5 ตัน', true]);

  for (const day of ['2026-12-30', '2027-02-26', '2027-02-30', 'x'])
    assert.equal((await admin.post(`/outbox/${old}/retry`, { effectiveOn: day })).body.error, 'outbox_day', day);
  const behind = await admin.post(`/outbox/${old}/retry`, { effectiveOn: '2027-02-21' });
  assert.equal(behind.body.error, 'outbox_day_next', 'the move of 20.02 would no longer be the newest one in SAP');
  const { messageId } = (await admin.post(`/outbox/${old}/retry`, { effectiveOn: '2027-01-01' })).body;
  assert.deepEqual([(await message(old)).status, (await message(old)).last_error], ['ยกเลิก', `ส่งใหม่เป็นรายการ ${messageId}`]);
  assert.equal((await message(newer)).status, 'ยกเลิก', 'and stands behind the new one now');
  assert.deepEqual(await round('2027-02-25T09:30'), [2, 0, 0]);
  assert.deepEqual((await intervals('310005-0')).map(i => i.slice(0, 2)),
    [['19000101', 'PRESS'], ['20270101', 'WELD'], ['20270220', 'PRESS']]);
});

test('the counting date of class 5000: refused by the screen layout, sent again after the field was opened', async () => {
  setNow('2027-02-25T15:00:00+07:00');
  const chairs = await send(101, '2027-02-25', { counted_on: '2027-02-25', count_note: 'CR-2027-00' }, COUNT);
  const press = await send(8, '2027-02-25', { counted_on: '2027-02-24', count_note: 'CR-2027-00' }, COUNT);
  assert.deepEqual(await round('2027-02-25T15:15'), [1, 0, 1]);
  assert.deepEqual([await state(chairs), (await message(press)).status], [['SAP ไม่รับ', 1, 'AIST', '001'], 'ส่งแล้ว']);
  assert.match((await message(chairs)).last_error, /^According to screen layout 5000, field IVDAT/);
  assert.equal(meaningOf('AIST 001').who, 'ทีม config ของ SAP');
  const admin = await w.as('ams.admin'), page = (await admin.get(`/outbox/${chairs}`)).body;
  assert.deepEqual([page.itemName, page.items, page.itemId, page.origin.roundNo], ['เก้าอี้สำนักงาน', 50, null, 'CR-2027-00']);
  assert.deepEqual((await admin.get(`/outbox/${chairs}/sap`)).body.values, {}, 'the reading service has not got these two');
  await sim('field', { asset_class: '5000', field: 'counted_on', open: true });
  await admin.post(`/outbox/${chairs}/retry`);
  assert.deepEqual(await round('2027-02-25T15:30'), [1, 0, 0]);
  const [anla] = (await sim('state', { asset: '500003-0' })).anla;
  assert.deepEqual([anla.ivdat, anla.invzu.trim()], ['20270225', 'CR-2027-00']);
});

test('cancelling a message without an answer asks SAP first', async () => {
  setNow('2027-02-25T16:00:00+07:00');
  const admin = await w.as('ams.admin'), id = await send(5, '2027-02-25', { serial_no: 'MG-1' }, TAG);
  const cancel = async (reason = 'ไม่ต้องส่งแล้ว') => (await admin.post(`/outbox/${id}/cancel`, { reason })).body.error;
  await sim('lose-answer');
  await round('2027-02-25T16:15');
  assert.equal(await cancel('  '), 'outbox_reason');
  await sim('down', { on: true });
  assert.equal(await cancel(), 'outbox_ask_sap');
  await sim('down', { on: false });
  assert.equal(await cancel(), 'outbox_in_sap');
  assert.equal((await message(id)).status, 'ส่งแล้ว', 'and the queue says so now');

  const lost = await send(5, '2027-02-25', { serial_no: 'MG-2' }, TAG);
  await sim('down', { on: true });
  await round('2027-02-25T16:30');
  await sim('down', { on: false });
  assert.equal((await admin.post(`/outbox/${lost}/cancel`, { reason: 'พิมพ์เลขผิด' })).status, 200, 'SAP never got this one');
  assert.deepEqual([(await message(lost)).status, (await message(lost)).last_error], ['ยกเลิก', 'พิมพ์เลขผิด']);
  await w.db.q(`update ams_outbox set status = 'รอส่ง', last_error = 'no_answer', sent_at = $2 where message_id = $1`,
    [lost, '2027-02-25T16:29:00+07:00']);
  assert.equal((await admin.post(`/outbox/${lost}/cancel`, { reason: 'x' })).body.error, 'outbox_sending', 'on its way');
});

test('a newer interval, also one that has not begun: corrected in AS02, then the same message goes again', async () => {
  setNow('2027-02-25T16:40:00+07:00');
  const wrong = { asset: '200006-0', fields: { room: 'P-05' } };
  await sim('change', { ...wrong, from: '2027-03-10' });
  const id = await send(6, '2027-02-25', { location: 'PRESS', room: 'P-01' }), admin = await w.as('ams.admin');
  assert.deepEqual(await round('2027-02-25T16:45'), [0, 0, 1]);
  assert.deepEqual(await state(id), ['SAP ไม่รับ', 1, 'ZAMS', '003']);
  assert.equal(meaningOf('ZAMS 003').then, 'person');
  assert.equal((await admin.post(`/outbox/${id}/retry`, { effectiveOn: '2027-03-10' })).body.error, 'outbox_day',
    'the day of the newest interval is no way out: it has not come yet');
  for (const from of ['2027-02-25', '2027-03-10'])
    await sim('change', { asset: '200006-0', from, fields: { location: 'PRESS', room: 'P-01' } });
  assert.equal((await admin.post(`/outbox/${id}/retry`)).body.messageId, id);
  assert.deepEqual(await round('2027-02-25T16:46'), [1, 0, 0]);
});
test('a number SAP has used for another change: the same change goes with a new number and the same day', async () => {
  setNow('2027-02-25T16:47:00+07:00');
  const id = await send(9, '2026-12-31', { serial_no: 'PB-9' }, TAG), admin = await w.as('ams.admin');
  await sap.change({                                  // what AMS sent before its database was set back
    message_id: String(id), kind: 'TAG', company_code: '1000', asset_no: '000000200008', sub_no: '0000',
    effective_on: '2027-02-25', fields: 'serial_no', serial_no: 'OLD-1',
  });
  assert.deepEqual(await round('2027-02-25T16:48'), [0, 0, 1]);
  assert.deepEqual(await state(id), ['SAP ไม่รับ', 1, 'ZAMS', '005']);
  assert.deepEqual([meaningOf('ZAMS 005').then, meaningOf('ZAMS 005').sameDay], ['anew', true]);
  const { messageId } = (await admin.post(`/outbox/${id}/retry`, { newNumber: true })).body;
  assert.deepEqual([(await message(messageId)).effective_on, (await message(id)).status], ['2026-12-31', 'ยกเลิก'],
    'a label may go with a day of the closed year');
  assert.deepEqual(await round('2027-02-25T16:59'), [1, 0, 0]);
  assert.equal((await message(messageId)).status, 'ส่งแล้ว');
});

test('the pages: who may look, who may press, filters, and what SAP has right now', async () => {
  setNow('2027-02-25T17:00:00+07:00');
  const id = await send(8, '2027-02-25', { location: 'PRESS', room: 'P-01', holder_no: '10000061' });
  assert.equal((await (await w.as('weld.keeper')).get('/outbox')).status, 403);
  for (const user of ['acc.asset', 'auditor']) {
    const reader = await w.as(user);
    assert.equal((await reader.get('/outbox')).status, 200);
    assert.equal((await reader.get(`/outbox/${id}`)).body.mayAct, false);
    for (const step of ['retry', 'cancel'])
      assert.equal((await reader.post(`/outbox/${id}/${step}`, { reason: 'x' })).status, 403);
  }
  const reader = await w.as('acc.asset');
  assert.deepEqual((await reader.get(`/outbox/${id}/sap`)).body.values, { location: 'PRESS', room: 'P-02', holder_no: null });
  await sim('down', { on: true });
  const copy = (await reader.get(`/outbox/${id}/sap`)).body;
  assert.deepEqual([copy.live, copy.values.room], [false, 'P-02'], 'SAP is down: the copy, and the page says so');
  await sim('down', { on: false });
  assert.equal(copy.error, 'sap_unreachable');
  await sim('right', { object: 'A_S_ANLKL', asset_class: '00002000', on: false });
  const refused = (await reader.get(`/outbox/${id}/sap`)).body;
  assert.deepEqual([refused.live, refused.error, refused.values.room], [false, 'sap_no_permission', 'P-02'], 'SAP did answer');
  await sim('right', { object: 'A_S_ANLKL', on: true });
  assert.equal((await reader.get(`/outbox/${id}/sap`)).body.error, null);

  setNow('2027-02-25T18:01:00+07:00');
  const late = (await reader.get('/outbox?status=late')).body;
  assert.deepEqual([late.total, late.rows[0].messageId, late.standsStill], [1, id, true], 'no round since 16:59');
  await round('2027-02-25T18:15');
  const day = (await reader.get('/outbox?from=2027-02-25&to=2027-02-25&status=' + encodeURIComponent('ส่งแล้ว'))).body;
  assert.equal(day.total, day.counts['ส่งแล้ว']);
  assert.ok(day.rows.every((r: any) => r.effectiveOn === '2027-02-25' && r.status === 'ส่งแล้ว'));
  assert.deepEqual([day.standsStill, day.nextRound], [false, '2027-02-25T11:30:00.000Z']);
  for (const wrong of ['999999', 'x', '1;drop'])
    assert.equal((await reader.get(`/outbox/${encodeURIComponent(wrong)}`)).body.error, 'outbox_unknown', wrong);
});

test('the clock of AMS calls the sender once in every quarter of an hour', async () => {
  setNow('2027-02-25T18:59:58+07:00');
  await tick(w.db);                                   // the round of 18:45. It takes so long that 19:00 passes
  const id = await send(6, '2027-02-25', { serial_no: 'DP-1' }, TAG);
  setNow('2027-02-25T18:59:59+07:00');
  await tick(w.db);
  assert.equal((await message(id)).tries, 0, 'this quarter had its round');
  setNow('2027-02-25T19:00:20+07:00');
  await tick(w.db);
  assert.equal((await message(id)).status, 'ส่งแล้ว', 'also when AMS was started in this very minute');
});

test('login refused, or a right is missing: one message is tried, then the whole queue stops with a reason', async () => {
  setNow('2027-02-26T09:00:00+07:00');
  const ids = [];
  for (const n of [7, 8]) ids.push(await send(n, '2027-02-26', { serial_no: `A-${n}` }, TAG));
  await sim('right', { object: 'A_S_ANLKL', on: false });
  assert.deepEqual(await round('2027-02-26T09:15'), [0, 1, 0]);
  assert.deepEqual([await state(ids[0]), await state(ids[1])], [['รอส่ง', 1, 'AA', '048'], ['รอส่ง', 0, null, null]]);
  const admin = await w.as('ams.admin'), [f] = (await admin.get('/freezes')).body;
  assert.deepEqual([f.active, f.reason], [true, meaningOf('AA 048').what]);
  assert.deepEqual(await round('2027-02-26T09:30'), [0, 0, 0]);
  await sim('right', { object: 'A_S_ANLKL', on: true });
  await admin.post(`/freezes/${f.freezeId}/release`);
  assert.deepEqual(await round('2027-02-26T09:45'), [2, 0, 0]);

  // the same user, another right: he may not call the service at all, and nobody should look for asset classes
  const third = await send(7, '2027-02-26', { serial_no: 'B-7' }, TAG);
  await sim('right', { object: 'S_SERVICE', service: 'ZAMS_CHANGE_V1_SRV', on: false });
  assert.deepEqual(await round('2027-02-26T09:46'), [0, 1, 0]);
  const service = meaningOf('/IWFND/CM_CONSUMER 101');
  assert.deepEqual([(await message(third)).sap_msg_id, service.then, service.who], ['/IWFND/CM_CONSUMER', 'stop', 'ทีมสิทธิ์ของ SAP']);
  const [g] = (await admin.get('/freezes')).body;
  assert.deepEqual([g.active, g.reason], [true, service.what]);
  assert.notEqual(service.what, meaningOf('AA 048').what);
  assert.match(service.next, /S_SERVICE/);
  await sim('right', { object: 'S_SERVICE', on: true });
  await admin.post(`/freezes/${g.freezeId}/release`);
  assert.deepEqual(await round('2027-02-26T09:57'), [1, 0, 0]);

  // the last test with this SAP client: after a refused login it does not ask again until AMS starts anew
  const last = await send(9, '2027-02-26', { serial_no: 'A-3' }, TAG);
  process.env.SAP_PASSWORD = 'wrong';
  assert.deepEqual(await round('2027-02-26T10:00'), [0, 1, 0]);
  assert.match((await message(last)).last_error, /^login: /);
  assert.equal((await admin.get('/freezes')).body[0].reason, meaningOf('login').what);
  assert.deepEqual(await round('2027-02-26T10:15'), [0, 0, 0], 'a few more attempts would lock the user in SAP');
  process.env.SAP_PASSWORD = 'demo';
});
