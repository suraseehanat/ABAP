// SAP and the way to it at their worst: answers that are late,
// lost, cut, exchanged, or that come from somebody else.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, afterEach, before, test } from 'node:test';
import { now, setNow } from '../server/clock.ts';
import { changeItem } from '../server/items.ts';
import { sendRound } from '../server/jobs/sender.ts';
import { readAll, readOne } from '../server/jobs/sync.ts';
import { confirmPeriod, readPosted } from '../server/jobs/values.ts';
import { loadUser } from '../server/auth.ts';
import { enqueue } from '../server/outbox.ts';
import { cancelMessage } from '../server/outbox-steps.ts';
import { codeOf, meaningOf } from '../shared/sap-messages.ts';
import { assetKey, itemId } from '../story/seed.ts';
import { proxyTo, type Answer } from './proxy.ts';
import { world } from './world.ts';

let sapProcess: ChildProcess, sapUrl: string, w: Awaited<ReturnType<typeof world>>, proxy: Awaited<ReturnType<typeof proxyTo>>;
before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'],
    { cwd: join(import.meta.dirname, '..'), env: { ...process.env, SAP_PORT: '0', SAP_DAY: '2027-02-15' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  sapUrl = `http://127.0.0.1:${port}`;
  proxy = await proxyTo(sapUrl);
  process.env.SAP_URL = proxy.url;
  w = await world([], '2027-02-15T05:00:00+07:00');
  await w.db.q('update ams_company set last_closed_year = 2026');
  await readAll(w.db);
});
after(async () => { sapProcess.removeAllListeners('exit'); sapProcess.kill(); proxy.stop(); await w.stop(); });
afterEach(async () => {
  proxy.middle = proxy.straight;
  await w.db.q(`update ams_outbox set status = 'ยกเลิก', sent_at = null where status <> 'ส่งแล้ว'`);
});

/** A thing goes to another room in AMS, and SAP has to hear about it. */
async function move(n: number, room: string, day = '2027-02-15'): Promise<number> {
  await changeItem(w.db, itemId(n), { room }, 'test');
  const { location } = (await w.db.one('select location from ams_item where item_id = $1', [itemId(n)]))!;
  return (await enqueue(w.db, { kind: 'ย้ายและส่งมอบ', itemId: itemId(n), effectiveOn: day, payload: { location, room } }))!;
}
const round = async (time: string) => {
  setNow(`2027-02-${time}:00+07:00`);
  const { sent, waiting, refused } = await sendRound(w.db);
  return [sent, waiting, refused];
};
const message = async (id: number) => (await w.db.one('select * from ams_outbox where message_id = $1', [id]))!;
const roomInSap = async (asset: string) => {
  const r = await fetch(`${sapUrl}/sim/state`, { method: 'POST', body: JSON.stringify({ asset }) });
  return (await r.json()).anlz.sort((a: any, b: any) => a.adatu.localeCompare(b.adatu)).at(-1).raumn.trim();
};
const conflicts = (n: number) => w.db.q(
  `select field, sap_value from ams_conflict where status <> 'ปิดแล้ว' and item_id = $1`, [itemId(n)]);
const html: Answer = { status: 200, type: 'text/html', body: '<html>Log on</html>' };

test('something else answers instead of our program: every message stays, and goes by itself when SAP is back', async () => {
  const ids = [await move(5, 'W-02'), await move(6, 'P-02'), await move(7, 'P-02'), await move(8, 'P-01')];
  const gateway = { error: { code: '/IWFND/MED/170', message: { value: 'No service found' } } };
  const wrong: Answer[] = [html, { ...html, status: 500 }, { status: 403, type: 'application/json', body: JSON.stringify(gateway) }];
  for (const [n, answer] of wrong.entries()) {
    proxy.middle = async (asked, pass) => asked.method === 'POST' ? answer : pass();
    assert.deepEqual(await round(`15T1${n}:15`), [0, 3, 0], 'after three it has seen enough');
  }
  proxy.middle = proxy.straight;
  assert.deepEqual(await round('15T14:15'), [4, 0, 0]);
  assert.equal((await message(ids[0])).status, 'ส่งแล้ว');
});

test('SAP broke down while it worked on a message: nobody knows whether it has saved, so the message stays', async () => {
  const id = await move(5, 'W-01');
  for (const [n, code] of ['SY/530', 'ZAMS/999', 'XY/001'].entries()) {
    const body = JSON.stringify({ error: { code, message: { value: 'Internal error' } } });
    proxy.middle = async (asked, pass) => asked.method === 'POST' ? { status: 500, type: 'application/json', body } : pass();
    assert.deepEqual(await round(`15T14:${15 * n + 16}`), [0, 1, 0], code);
    const m = await message(id);
    assert.deepEqual([m.status, m.sap_msg_id, m.last_error], ['รอส่ง', null, `service: ${code.replace('/', ' ')} Internal error`]);
    assert.equal(meaningOf(codeOf(null, m.last_error)).who, 'ทีม ABAP', 'the page says who has to look');
  }
  const refused = JSON.stringify({ error: { code: 'XY/001', message: { value: 'No' } } });
  proxy.middle = async (asked, pass) => asked.method === 'POST' ? { status: 400, type: 'application/json', body: refused } : pass();
  assert.deepEqual(await round('15T14:58'), [0, 0, 1], '400: SAP has looked at the change and does not want it');
  assert.deepEqual([(await message(id)).sap_msg_id, (await message(id)).last_error], ['XY', 'No']);
});

test('three messages without an answer do not keep the others from going', async () => {
  const slow = [await move(5, 'W-01'), await move(6, 'P-01'), await move(7, 'P-01')], other = await move(8, 'P-02');
  proxy.middle = async (asked, pass) => slow.some(id => asked.body.includes(`"message_id":"${id}"`)) ? null : pass();
  assert.deepEqual(await round('15T15:15'), [0, 3, 0]);
  assert.equal((await round('15T15:30'))[0], 1);
  assert.equal((await message(other)).status, 'ส่งแล้ว');
});

test('half an answer is no answer: the message goes again, a reading is tried again', async () => {
  const id = await move(9, 'P-01');
  const half = (a: Answer): Answer => ({ ...a, body: a.body.slice(0, 40) });
  proxy.middle = async (asked, pass) => asked.method === 'POST' ? half(await pass()) : pass();
  assert.deepEqual(await round('15T16:15'), [0, 1, 0]);
  assert.match((await message(id)).last_error, /^no_answer/);
  const admin = (await loadUser(w.db, 'ams.admin'))!;
  proxy.middle = async (_, pass) => half(await pass());
  assert.match((await readAll(w.db)).error!, /^sap_unreachable/);
  proxy.middle = proxy.straight;
  await assert.rejects(cancelMessage(w.db, admin, id, 'x'), { code: 'outbox_in_sap' }, 'whoever cancels it asks SAP first');
});

test('a second move while the first message is still inside SAP does not overtake it', async () => {
  const first = await move(12, 'W-02');
  let second = 0;
  proxy.middle = async (asked, pass) => {
    if (asked.method !== 'POST' || second) return pass();
    second = await move(12, 'W-01');                  // at this moment the keeper moves it back
    await pass();                                     // SAP is slow, and its answer never comes
    return null;
  };
  await round('15T17:15');
  assert.deepEqual([(await message(first)).status, (await message(second)).tries], ['ยกเลิก', 0]);
  assert.equal(await roomInSap('200012-0'), 'W-02');
  assert.deepEqual(await round('15T17:30'), [1, 0, 0]);
  assert.equal(await roomInSap('200012-0'), 'W-01', 'the newer place comes last');
});
test('what our own lost message has changed in SAP is not typed by somebody', async () => {
  await move(12, 'W-02');
  proxy.middle = async (asked, pass) => { const a = await pass(); return asked.method === 'POST' ? null : a; };
  await round('15T18:15');
  const next = await move(12, 'W-01');
  proxy.middle = async () => null;
  await round('15T18:30');
  proxy.middle = proxy.straight;
  setNow('2027-02-16T05:00:00+07:00');
  await readAll(w.db);
  assert.deepEqual(await conflicts(12), []);
  assert.equal((await message(next)).status, 'รอส่ง');
});
test('emptied in SAP while a message waits that nobody has sent yet: somebody has to look', async () => {
  await w.db.q(`insert into ams_room values ('1000', 'OFFICE', 'B-202')`);
  const id = await move(41, 'B-202', '2027-02-16');
  const change = { asset: '320011-0', from: '2027-02-15', fields: { room: '' } };
  await fetch(`${sapUrl}/sim/change`, { method: 'POST', body: JSON.stringify(change) });
  setNow('2027-02-16T05:01:00+07:00');
  await readAll(w.db);
  assert.deepEqual(await conflicts(41), [{ field: 'room', sap_value: null }]);
  assert.equal((await message(id)).status, 'ยกเลิก');
});

test('a reading that began before SAP had our change does not open a conflict about it', async () => {
  setNow('2027-02-16T15:15:00+07:00');
  const id = await move(9, 'P-02', '2027-02-16');
  let reading: Promise<unknown> | undefined, sent = () => { };
  const sending = new Promise<void>(ok => { sent = ok; });
  proxy.middle = async (asked, pass) => {
    if (asked.url.includes('key_date=')) return null; // the look at the asset after sending gets no answer
    if (asked.method === 'GET') { const old = await pass(); if (reading) await sending; return old; }
    reading = readAll(w.db);                          // somebody presses อ่านใหม่ทั้งบริษัท, and SAP lists the old room
    await new Promise(ok => setTimeout(ok, 500));
    return pass();
  };
  await sendRound(w.db);
  sent();
  await reading;
  assert.equal((await message(id)).status, 'ส่งแล้ว');
  assert.deepEqual(await conflicts(9), []);
});

test('an answer to another question is refused', async () => {
  const other = (from: string, to: string) => {
    proxy.middle = async (_, pass) => { const a = await pass(); return { ...a, body: a.body.replaceAll(from, to) }; };
  };
  other('200005', '200012');
  await assert.rejects(readOne(w.db, assetKey('200005-0')), { code: 'sap_service' });
  const id = await move(6, 'P-02', '2027-02-16');
  other(`"message_id":"${id}"`, '"message_id":"777"');
  assert.deepEqual(await round('16T16:15'), [0, 1, 0]);
  const period = { company: '1000', year: 2027, period: 1 };
  await confirmPeriod(w.db, (await loadUser(w.db, 'acc.asset'))!, period, { '00002000': '1' });
  other(`/Date(${Date.parse('2027-01-31')})/`, `/Date(${Date.parse('2026-12-31')})/`);
  assert.match((await readPosted(w.db, period)).error!, /another question/);
  assert.equal(now().toISOString().slice(0, 10), '2027-02-16');
});
test('a list whose next page is always the same one comes to an end', { timeout: 10_000 }, async () => {
  proxy.middle = async (asked, pass) => {
    const a = await pass(), page = JSON.parse(a.body);
    return page.d?.results ? { ...a, body: JSON.stringify({ d: { ...page.d, __next: `http://sap${asked.url}` } }) } : a;
  };
  assert.match((await readAll(w.db)).error!, /repeats the page/);
});
