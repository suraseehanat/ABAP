// The service that writes, over HTTP: the afternoon of 15 February 2027, repeated messages, and everything SAP refuses.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, before, test } from 'node:test';

const SERVICE = '/sap/opu/odata/sap/ZAMS_CHANGE_V1_SRV', LOGIN = 'Basic ' + Buffer.from('AMSRFC01:demo').toString('base64');
type Row = Record<string, any>;
interface Answer { status: number; d: Row; error: { code: string; message: { value: string } } }
let sap: ChildProcess, base: string, session: Record<string, string>;

before(async () => {
  sap = spawn('node', ['mock-sap/server.mjs'],
    { cwd: join(import.meta.dirname, '..'), env: { ...process.env, SAP_PORT: '0', SAP_DAY: '2027-02-15' } });
  sap.stderr!.on('data', d => process.stderr.write(d));
  base = await new Promise<string>((ok, no) => {
    sap.stdout!.on('data', d => {
      const port = /simulated SAP on (\d+)/.exec(String(d))?.[1];
      if (port) ok(`http://127.0.0.1:${port}`);
    });
    sap.on('exit', c => no(new Error(`the simulated SAP ended with ${c}`)));
  });
  const r = await fetch(`${base}${SERVICE}/?$format=json`, { headers: { authorization: LOGIN, 'x-csrf-token': 'Fetch' } });
  const cookie = r.headers.get('set-cookie')!.split(';')[0];
  session = { authorization: LOGIN, 'x-csrf-token': r.headers.get('x-csrf-token')!, cookie };
});
after(() => { sap.removeAllListeners('exit'); sap.kill(); });

const ask = async (path: string, init: RequestInit = {}): Promise<Answer> => {
  const headers = { ...session, 'content-type': 'application/json', accept: 'application/json' };
  const r = await fetch(`${base}${SERVICE}/${path}`, { headers, ...init });
  return { status: r.status, ...(await r.json()) as any };
};
const send = (change: Row) => ask('ChangeSet', { method: 'POST', body: JSON.stringify(change) });
const answerTo = (id: string) => ask(`ChangeSet('${id}')`);
const sim = async (what: string, body: object = {}) =>
  (await fetch(`${base}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) })).json() as Promise<any>;
const intervals = async (asset: string) => ((await sim('state', { asset })).anlz as Row[])
  .map(r => [r.adatu, r.bdatu, r.stort.trim(), r.raumn.trim()]).sort();
const record = async (asset: string): Promise<Row> => (await sim('state', { asset })).anla[0];

/** A message as AMS sends it. Every call takes a new ID unless the test names one. */
let last = 100;
const message = (asset: string, kind: string, day: string, values: Row): Row => {
  const [number, sub] = asset.split('-');
  return {
    message_id: String(++last), kind,
    company_code: '1000', asset_no: number.padStart(12, '0'), sub_no: sub.padStart(4, '0'),
    effective_on: `${day}T00:00:00`, fields: Object.keys(values).join(), ...values,
  };
};
const refusal = async (change: Row) => {
  const { status, error } = await send(change);
  return [status, error?.code, error?.message.value];
};

const moved = message('200012-0', 'MOVE', '2027-02-15', { location: 'WELD', room: 'W-02' });
const TWO = [['19000101', '20270214', 'WELD', 'W-01'], ['20270215', '99991231', 'WELD', 'W-02']];

test('15.02.2027: locked at 15:15, no answer at 15:30, done at 15:45', async t => {
  await t.test('15:15 AAUSER01 has the asset open', async () => {
    await sim('lock', { asset: '200012-0', user: 'AAUSER01' });
    assert.deepEqual(await refusal(moved), [400, 'AA/003', 'Asset 1000 200012 0 is being processed by user AAUSER01']);
    assert.equal((await intervals('200012-0')).length, 1);
    assert.equal((await answerTo(moved.message_id)).error.code, 'ZAMS/006');       // a refused message may come again
    await sim('unlock', { asset: '200012-0' });
  });
  await t.test('15:30 SAP saves, and the line is cut', async () => {
    await sim('lose-answer');
    await assert.rejects(send(moved), /fetch failed/);
    assert.deepEqual(await intervals('200012-0'), TWO);
  });
  await t.test('15:45 the same message gets its answer and writes nothing', async () => {
    const { status, d } = await send(moved);
    assert.deepEqual([status, d.done, d.written, d.changed_at.slice(0, 10)], [201, 'X', 'X', '2027-02-15']);
    assert.deepEqual(await intervals('200012-0'), TWO);
    assert.equal((await answerTo(moved.message_id)).d.changed_at, d.changed_at);
  });
});

test('a repeated message does not undo what an accountant did in between', async () => {
  await sim('change', { asset: '200012-0', from: '2027-02-15', fields: { room: 'W-01' } });
  assert.equal((await send(moved)).d.done, 'X');
  assert.deepEqual((await intervals('200012-0'))[1], ['20270215', '99991231', 'WELD', 'W-01']);

  const decided = await send({ ...moved, message_id: '900' });               // a person decides: AMS is right. A new message.
  assert.equal(decided.d.written, 'X');
  assert.deepEqual(await intervals('200012-0'), TWO, 'the wrong interval was corrected, no third one came');
});

test('SAP has the value already: done, but not written', async () => {
  const { d } = await send({ ...moved, message_id: '901' });
  assert.deepEqual([d.done, d.written], ['X', '']);
});

test('the same message twice at the same moment is saved once', async () => {
  const change = message('200009-0', 'MOVE', '2027-02-15', { room: 'P-01' });
  const [a, b] = await Promise.all([send(change), send(change)]);
  assert.deepEqual([a.status, b.status], [201, 201]);
  assert.deepEqual(a.d, b.d);
  assert.equal((await intervals('200009-0')).length, 2);
});

test('an ID that was used for another change is refused', async () => {
  const other = message('200009-0', 'MOVE', '2027-02-15', { room: 'P-02' });
  assert.deepEqual(await refusal({ ...other, message_id: moved.message_id }),
    [400, 'ZAMS/005', `Message ${moved.message_id} was already used for another change of asset 200012 0`]);
  assert.deepEqual(await refusal({ ...moved, room: 'W-07' }),
    [400, 'ZAMS/005', `Message ${moved.message_id} was already used for another change of asset 200012 0`]);
});

test('a location without a room empties the room, a field that is not named stays', async () => {
  await send(message('320015-0', 'MOVE', '2027-02-15', { holder_no: '10000074' }));
  const [row] = (await sim('state', { asset: '320015-0' })).anlz.filter((r: Row) => r.bdatu === '99991231');
  assert.deepEqual([row.pernr, row.raumn.trim()], ['10000074', 'B-201']);
  await send(message('320015-0', 'MOVE', '2027-02-16', { location: 'OFFICE', room: null }));
  const [now] = (await sim('state', { asset: '320015-0' })).anlz.filter((r: Row) => r.bdatu === '99991231');
  assert.deepEqual([now.pernr, now.stort.trim(), now.raumn.trim(), now.kostl], ['10000074', 'OFFICE', '', '0000001040']);
});

test('what does not fit is refused before anything is written', async () => {
  const before = await sim('state', { asset: '200008-0' });
  const move = (day: string, values: Row) => refusal(message('200008-0', 'MOVE', day, values));
  assert.deepEqual(await move('2027-02-15', { location: 'WH01', room: '' }),
    [400, '00/058', 'Entry 1000 WH01  does not exist in T499S (check entry)']);
  assert.deepEqual(await move('2026-12-31', { room: 'P-01' }),
    [400, 'AY/257', 'Interval in closed fiscal year: editing not possible']);
  assert.deepEqual(await move('2027-02-15', { room: 'P-01', cost_center: '0000001040' }),
    [400, 'ZAMS/002', 'Field COST_CENTER is not allowed in a message of kind MOVE']);
  assert.deepEqual(await move('2027-02-15', { tag_no: 'TC-MC-9999' }),
    [400, 'ZAMS/002', 'Field TAG_NO is not allowed in a message of kind MOVE']);
  assert.deepEqual(await move('2027-02-15', {}), [400, 'ZAMS/001', 'The message has no fields']);
  assert.deepEqual(await refusal(message('200008-0', 'SELL', '2027-02-15', { room: 'P-01' })),
    [400, 'ZAMS/008', 'Kind of message SELL is not known, use MOVE, TAG or COUNT']);
  assert.deepEqual(await refusal(message('200099-0', 'MOVE', '2027-02-15', { room: 'P-01' })),
    [400, 'AA/001', 'Asset 200099 0 not in company code 1000']);
  assert.deepEqual(await sim('state', { asset: '200008-0' }), before);
});

test('a place that is older than the newest interval goes to a person', async () => {
  await send(message('200007-0', 'MOVE', '2027-02-15', { room: 'P-02' }));
  assert.deepEqual(await refusal(message('200007-0', 'MOVE', '2027-02-14', { room: 'P-03' })),
    [400, 'ZAMS/003', 'Asset 200007 0 has a newer interval from 2027-02-15, change from 2027-02-14 not possible']);
});

test('that the day has the place already is not enough, when the asset stands somewhere else since then', async () => {
  await send(message('200006-0', 'MOVE', '2027-02-14', { room: 'P-05' }));
  await send(message('200006-0', 'MOVE', '2027-02-15', { room: 'P-06' }));
  assert.equal((await refusal(message('200006-0', 'MOVE', '2027-02-14', { room: 'P-05' })))[1], 'ZAMS/003');
  const { d } = await send(message('200006-0', 'MOVE', '2027-02-14', { location: 'PRESS' }));       // the same on both days
  assert.deepEqual([d.done, d.written], ['X', '']);
});

test('label, serial number and count change the record and leave the intervals alone', async () => {
  await send(message('310005-0', 'TAG', '2027-02-15', { tag_no: 'tc-vh-0005', serial_no: '4711' }));
  await send(message('310005-0', 'COUNT', '2027-02-15', { counted_on: '2027-02-12T00:00:00', count_note: 'CR-2027-01' }));
  const a = await record('310005-0');
  assert.deepEqual([a.invnr, a.sernr, a.ivdat, a.invzu, a.inken].map(v => v.trim()),
    ['TC-VH-0005', '000000000000004711', '20270212', 'CR-2027-01', 'X']);
  assert.equal((await intervals('310005-0')).length, 1);
});

test('the inventory date of the chairs waits until somebody opens the field for class 5000', async () => {
  const counted = message('500003-0', 'COUNT', '2027-02-15', { counted_on: '2027-02-12T00:00:00', count_note: 'CR-2027-01' });
  assert.deepEqual(await refusal(counted),
    [400, 'AIST/001', 'According to screen layout 5000, field IVDAT of asset 500003 0 cannot be changed']);
  await sim('field', { asset_class: '5000', field: 'counted_on', open: true });
  assert.equal((await send(counted)).d.written, 'X');                          // the same message, sent again by a person
});

test('a test run goes the whole way and leaves nothing behind', async () => {
  const trial = message('200008-0', 'MOVE', '2027-02-15', { room: 'P-01' });
  const { status, d } = await send({ ...trial, test_run: 'X' });
  assert.deepEqual([status, d.done, d.written], [201, '', '']);
  assert.equal((await intervals('200008-0')).length, 1);
  assert.equal((await send(trial)).d.written, 'X');
});

test('without the right to change, or without a token, nothing happens', async () => {
  const change = message('200013-0', 'MOVE', '2027-02-15', { room: 'W-02' });
  await sim('right', { object: 'A_S_ANLKL', on: false });
  assert.deepEqual(await refusal(change), [400, 'AA/048', 'Authorization missing for A_S_ANLKL 02 1000 00002000']);
  await sim('right', { object: 'A_S_ANLKL', on: true });

  const { 'x-csrf-token': _, ...noToken } = session;
  const r = await fetch(`${base}${SERVICE}/ChangeSet`, { method: 'POST', headers: noToken, body: JSON.stringify(change) });
  assert.deepEqual([r.status, r.headers.get('x-csrf-token')], [403, 'Required']);
  assert.equal((await intervals('200013-0')).length, 1);
});

test('the buttons say what they need', async () => {
  assert.match((await sim('lock', { asset: '999999-0', user: 'AAUSER01' })).error.message.value, /no asset 999999-0/);
  assert.match((await sim('field', { asset_class: '5000', field: 'color', open: true })).error.message.value, /location, room/);
});

test('reset brings back the first morning, also for message numbers SAP has seen before', async () => {
  const change = message('200013-0', 'MOVE', '2027-02-15', { room: 'W-02' });
  assert.equal((await send(change)).d.written, 'X');
  await sim('reset');
  assert.equal((await intervals('200013-0')).length, 1);
  assert.equal((await answerTo(change.message_id)).status, 404);
  assert.equal((await send(message('500003-0', 'COUNT', '2027-01-11', { counted_on: '2027-01-11T00:00:00' }))).status, 400);
});
