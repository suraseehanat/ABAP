// The daily reading: what is written, what is not, and the words for what has changed.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import http from 'node:http';
import type { AddressInfo } from 'node:net';
import { join } from 'node:path';
import { after, before, beforeEach, test } from 'node:test';
import { setNow } from '../server/clock.ts';
import { changes } from '../server/jobs/changes.ts';
import { readCodes } from '../server/jobs/codes.ts';
import { overdue, workingDay } from '../server/jobs/remind.ts';
import { openRun } from '../server/jobs/runs.ts';
import { due, start, tick } from '../server/jobs/scheduler.ts';
import { readAll, readOne } from '../server/jobs/sync.ts';
import { routes as codeRoutes } from '../server/routes/codes.ts';
import { routes as requestRoutes } from '../server/routes/requests.ts';
import { routes } from '../server/routes/sync.ts';
import type { SapEventRow } from '../shared/types.ts';
import { assetKey } from '../story/seed.ts';
import { world } from './world.ts';

const ROOT = join(import.meta.dirname, '..');
let sapProcess: ChildProcess, sapUrl: string, w: Awaited<ReturnType<typeof world>>;
const sim = async (what: string, body: object = {}) => {
  const r = await fetch(`${sapUrl}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) });
  assert.equal(r.status, 200, await r.text());
};
before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  sapUrl = `http://127.0.0.1:${port}`;
  w = await world([...routes, ...codeRoutes, ...requestRoutes], '2027-01-12T05:00:00+07:00');
});
after(async () => { sapProcess.kill(); await w.stop(); });
beforeEach(() => { process.env.SAP_URL = sapUrl; });

/** The clocks of AMS and SAP go on together. */
async function morning(date: string, time = '05:00') { await sim('day', { date }); setNow(`${date}T${time}:00+07:00`); }
const eventsOf = async (runId: number) => (await w.db.q('select * from ams_sap_event where run_id = $1 order by event_id', [runId]))
  .map(e => [`${Number(e.asset_no)}-${Number(e.sub_no)}`, e.kind, e.field, e.old_value, e.new_value, e.event_date, e.amount]);
const copyOf = (no: string) => w.db.one(`select * from ams_sap_asset where asset_no = $1 and sub_no = $2 and value_type = 'plan'
  order by value_date desc limit 1`, [assetKey(no).assetNo, assetKey(no).subNo]);
const snapshot = () => w.db.q('select * from ams_sap_asset order by asset_no, sub_no, value_date');

test('the first reading: 14 assets, all of them new, and no question whether something is missing', async () => {
  const run = await readAll(w.db);
  assert.deepEqual([run.error, run.readCount, run.changedCount], [null, 14, 14]);
  const events = await eventsOf(run.runId);
  assert.deepEqual(new Set(events.map(e => e[1])), new Set(['ทะเบียนใหม่']));
  assert.deepEqual(events.find(e => e[0] === '200012-0'),
    ['200012-0', 'ทะเบียนใหม่', null, null, null, '2026-12-09', '1200000.00']);
  const copy = (await copyOf('200012-0'))!;
  assert.deepEqual([copy.cost_center, copy.room, copy.apc, copy.nbv, copy.value_date],
    ['0000001010', 'W-01', '1200000.00', '940000.00', '2027-12-31']);
  assert.equal(copy.read_at, run.startedAt, 'the time of the question, not of the answer');
});
test('a morning without news writes no event, only the time of reading', async () => {
  await morning('2027-01-13');
  const run = await readAll(w.db);
  assert.deepEqual([run.readCount, run.changedCount, await eventsOf(run.runId)], [14, 0, []]);
  assert.equal((await copyOf('200012-0'))!.read_at, run.startedAt);
});
test('the days of January in the words of the handbook', async () => {
  await morning('2027-01-21');
  const run = await readAll(w.db);
  assert.deepEqual(await eventsOf(run.runId), [
    ['200013-0', 'มีมูลค่า', 'first_acq_date', null, '2027-01-20', '2027-01-20', '480000.00'],
    ['200015-0', 'ตัดออก', 'deactivation_date', null, '2027-01-20', '2027-01-20', '108000.00'],     // the costs before they went
    ['320017-0', 'ทะเบียนใหม่', null, null, '000000200015-0000', '2027-01-20', '108000.00'],
  ]);
  await morning('2027-02-01', '09:00');
  await sim('change', { asset: '320015-0', from: '2027-02-01', fields: { holder_no: '10000074' } });
  await morning('2027-02-02');
  const next = await readAll(w.db);
  assert.deepEqual([next.readCount, next.changedCount], [15, 2]);
  assert.deepEqual(await eventsOf(next.runId), [
    ['320015-0', 'ผู้ถือครองเปลี่ยน', 'holder_no', '10000061', '10000074', null, null],
    ['320017-0', 'cost center เปลี่ยน', 'cost_center', null, '0000001040', null, null],
  ]);
});
test('one asset: compared like the daily run, so the morning has nothing left to tell', async () => {
  setNow('2027-02-02T10:00:00+07:00');
  await sim('change', { asset: '200012-0', from: '2027-02-02', fields: { room: 'W-02' } });
  const keeper = await w.as('weld.keeper');
  assert.equal((await keeper.post('/items/M-000012/refresh')).status, 200);
  assert.equal((await copyOf('200012-0'))!.room, 'W-02');
  const single = (await w.db.one(`select * from ams_sync_log where mode = 'single'`))!;
  assert.deepEqual([single.about, single.read_count, single.changed_count], ['200012-0', 1, 1]);
  assert.deepEqual(await eventsOf(single.run_id), [['200012-0', 'ที่ตั้งเปลี่ยน', 'room', 'W-01', 'W-02', null, null]]);
  await keeper.post('/items/M-000012/refresh');
  assert.equal((await w.db.one(`select count(*)::int as n from ams_sap_event where kind = 'ที่ตั้งเปลี่ยน'`))!.n, 1, 'pressed twice, told once');
  await morning('2027-02-03');
  assert.equal((await readAll(w.db)).changedCount, 0);
});

test('whoever asks for a retirement makes AMS read the asset again: the head decides on the costs of today', async () => {
  const keeper = await w.as('press.keeper'), body = { type: 'ตัดออก', reason: 'ขาย', itemIds: ['M-000006'] };
  const { requestNo } = (await keeper.post('/requests', body)).body;
  const read = `select error from ams_sync_log where mode = 'single' and about = '200006-0' and finished_at is not null`;
  for (let i = 0; i < 100 && !await w.db.one(read); i++) await new Promise(ok => setTimeout(ok, 20));
  assert.deepEqual(await w.db.one(read), { error: null });
  await keeper.post(`/requests/${requestNo}/cancel`);
});

/** Stands between AMS and SAP and lets a test spoil or delay the answers. */
async function between(change: (d: any, url: string) => unknown) {
  const server = http.createServer(async (req, res) => {
    const answer = await fetch(sapUrl + req.url, { headers: { authorization: req.headers.authorization! } }), body: any = await answer.json();
    if (await change(body.d, req.url!) === 'broken') return res.writeHead(500).end();
    res.writeHead(answer.status).end(JSON.stringify(body));
  });
  await new Promise<void>(ok => server.listen(0, '127.0.0.1', ok));
  process.env.SAP_URL = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
  return () => { process.env.SAP_URL = sapUrl; server.closeAllConnections(); server.close(); };
}
test('a run that fails on the second page writes nothing but its own failure', async () => {
  const before = await snapshot(), stop = await between((_, url) => url.includes('skiptoken') && 'broken');
  const run = await readAll(w.db);
  stop();
  assert.match(run.error!, /^sap_service: HTTP 500/);
  assert.ok(run.finishedAt); assert.equal(run.readCount, null);
  assert.deepEqual(await snapshot(), before);
});
test('SAP down, a right taken away: the copy stays and the row says which of the two', async () => {
  const before = await snapshot();
  await sim('down', { on: true });
  assert.match((await readAll(w.db)).error!, /^sap_unreachable: /);
  const answer = await (await w.as('weld.keeper')).post('/items/M-000012/refresh');
  assert.deepEqual([answer.status, answer.body.error], [502, 'sap_unreachable']);
  await sim('down', { on: false });
  await sim('right', { object: 'A_S_ANLKL', asset_class: '00003200', on: false });
  assert.match((await readAll(w.db)).error!, /^sap_no_permission: .*00003200/);
  await sim('right', { object: 'A_S_ANLKL', on: true });
  assert.deepEqual(await snapshot(), before);
});
test('assets that disappear: a few are told once, many stop the run until somebody has looked', async () => {
  const without = (numbers: string[]) => between(d => { d.results = d.results.filter((r: any) => !numbers.includes(r.asset_no)); });
  let stop = await without(['320011', '200006', '200007', '200008']);
  const stopped = await readAll(w.db);
  assert.equal(stopped.error, 'sync_gone: 200006-0, 200007-0, 200008-0, 320011-0');
  stop();
  stop = await without(['320011']);
  const run = await readAll(w.db);
  assert.deepEqual([run.readCount, await eventsOf(run.runId)], [14, [['320011-0', 'หาไม่เจอใน SAP', null, null, null, null, '36000.00']]]);
  assert.equal((await readAll(w.db)).changedCount, 0, 'told once');
  assert.ok(await copyOf('320011-0'), 'its row stays');
  stop();
  stop = await without(['320011', '200006', '200007', '200008', '200009']);
  assert.deepEqual((await readAll(w.db)).error, 'sync_gone: 200006-0, 200007-0, 200008-0, 200009-0');
  assert.deepEqual([(await readAll(w.db, true)).changedCount, (await readAll(w.db)).error], [4, null], 'the administrator says it is true');
  stop();
  assert.equal((await readAll(w.db)).changedCount, 0, 'all back, nothing about them has changed');
});
test('an answer that comes late does not write over a newer one', async () => {
  let goOn = () => { };
  const wait = new Promise<void>(ok => { goOn = ok; });
  const stop = await between(async (_, url) => { if (url.includes('$filter')) await wait; });
  const slow = readAll(w.db);                          // SAP has made its answer with room W-02 and holds it back
  await new Promise(ok => setTimeout(ok, 300));
  process.env.SAP_URL = sapUrl;
  await sim('change', { asset: '200012-0', from: '2027-02-02', fields: { room: 'W-01' } });
  setNow('2027-02-03T05:01:00+07:00');
  await readOne(w.db, assetKey('200012-0'));
  goOn();
  const run = await slow;
  stop();
  assert.deepEqual([run.error, run.changedCount], [null, 0]);
  assert.equal((await copyOf('200012-0'))!.room, 'W-01');
});
test('one run at a time; one that crashed is closed after an hour', async () => {
  const [a, b] = await Promise.allSettled([readAll(w.db), readAll(w.db)]);
  assert.deepEqual([a.status, b.status].sort(), ['fulfilled', 'rejected']);
  setNow('2027-02-03T06:00:00+07:00');
  const crashed = await openRun(w.db, 'master');       // and the program ends here
  await assert.rejects(readAll(w.db), { code: 'sync_running' });
  assert.equal((await (await w.as('ams.admin')).post('/sync')).body.error, 'sync_running');
  setNow('2027-02-03T07:00:01+07:00');
  assert.equal((await readAll(w.db)).error, null);
  assert.equal((await w.db.one('select error from ams_sync_log where run_id = $1', [crashed.runId]))!.error, 'sync_crashed');
});

test('what two readings of one asset mean', () => {
  const was = {
    deactivation_date: null, first_acq_date: '2025-01-06', quantity: '1.000', room: 'P-02', life_years: 5,
    apc: '1800000.00', nbv: '720000.00', value_date: '2027-12-31',
  };
  const say = (to: object, from: object = {}) =>
    changes({ ...was, ...from }, { ...was, ...from, ...to }).map(c => [c.kind, c.field, c.amount]);
  assert.deepEqual(say({ apc: '1860000.00', nbv: '744000.00' }), [['ราคาทุนเปลี่ยน', 'apc', '1860000.00']]);
  assert.deepEqual(say({ apc: '0.00', nbv: '0.00' }), [['กลับรายการซื้อ', 'apc', '1800000.00']]);
  assert.deepEqual(say({ apc: '1620000.00', quantity: '45.000' }), [['จำนวนเปลี่ยน', 'quantity', '1620000.00']]);
  const gone = { deactivation_date: '2027-06-30', apc: '0.00', nbv: '0.00' };
  assert.deepEqual(say({ ...gone, room: 'P-01' }), [['ตัดออก', 'deactivation_date', '1800000.00'], ['ที่ตั้งเปลี่ยน', 'room', null]]);
  assert.deepEqual(say({ deactivation_date: null, apc: '1800000.00' }, gone), [['กลับรายการตัดออก', 'deactivation_date', '1800000.00']]);
  assert.deepEqual(say({ deactivation_date: null }, gone), [['ข้อมูลอื่นเปลี่ยน', 'deactivation_date', '0.00']], 'only the date was deleted');
  assert.deepEqual(say({ life_years: 7, nbv: '900000.00' }), [['ข้อมูลอื่นเปลี่ยน', 'life_years', null]]);
  assert.deepEqual(say({ nbv: '480000.00' }), [['ข้อมูลอื่นเปลี่ยน', 'nbv', '1800000.00']]);
  assert.deepEqual(say({ nbv: '360000.00', value_date: '2028-12-31' }), [], '1 January: a new plan is no news');
});
test('1 January: every plan moves on, the old rows stay', async () => {
  await morning('2027-12-31'); await readAll(w.db);
  await morning('2028-01-01');
  const run = await readAll(w.db);
  assert.deepEqual([run.error, run.changedCount], [null, 0]);
  const plans = await w.db.q(`select value_date, nbv from ams_sap_asset
    where asset_no = '000000200012' and sub_no = '0000' and value_type = 'plan' order by 1`);
  assert.deepEqual(plans.map(p => [p.value_date, p.nbv]), [['2027-12-31', '940000.00'], ['2028-12-31', '700000.00']]);
});

test('codes: a new one waits, a renamed one is written down, one that vanished is closed and can come back', async () => {
  assert.deepEqual([(await readCodes(w.db)).readCount, (await readCodes(w.db)).changedCount], [11, 0]);
  await sim('put', { table: 'T499S', row: { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' } });
  await sim('put', { table: 'T499S', row: { werks: '1000', stand: 'WELD', ktext: 'Welding hall' } });
  assert.equal((await readCodes(w.db)).changedCount, 2);
  const admin = await w.as('ams.admin'), page = async () => (await admin.get('/codes')).body;
  const status = async (location: string) => (await page()).locations.find((l: any) => l.location === location).status;
  assert.equal(await status('WH02'), 'ใหม่ รอเปิดใช้');
  assert.deepEqual((await page()).renamed, [{ code: '1000 WELD', from: 'Welding area', to: 'Welding hall' }]);
  assert.equal((await admin.post('/codes/open', { plant: '1100', location: 'WH02' })).status, 200);
  assert.equal((await admin.post('/codes/open', { plant: '1100', location: 'WH02' })).status, 200, 'twice does no harm');
  assert.equal(await status('WH02'), 'ใช้อยู่');

  let stop = await between((d, url) => { if (url.includes('LocationSet')) d.results = d.results.filter((l: any) => l.location !== 'WH02'); });
  await readCodes(w.db); stop();
  assert.equal(await status('WH02'), 'ปิดไม่ให้เลือก');
  assert.equal((await admin.post('/codes/open', { plant: '1100', location: 'WH02' })).body.error, 'code_closed');
  await readCodes(w.db);
  assert.equal(await status('WH02'), 'ใหม่ รอเปิดใช้');
  stop = await between((d, url) => { if (url.includes('LocationSet')) d.results = []; });
  assert.equal((await readCodes(w.db)).error, 'sync_incomplete: ams_ref_location'); stop();
  assert.equal(await status('WELD'), 'ใช้อยู่');
  assert.equal((await admin.post('/codes/open', { plant: '1000', location: 'NOWHERE' })).status, 404);
});
test('a cost center that goes on in a new period needs nobody to open it', async () => {
  const stop = await between((d, url) => {
    if (!url.includes('CostCenterSet')) return;
    const office = d.results.find((c: any) => c.cost_center === '1040'), split = `/Date(${Date.UTC(2028, 5, 30)})/`;
    d.results.push({ ...office, valid_to: split }); office.valid_from = `/Date(${Date.UTC(2028, 6, 1)})/`;
  });
  await readCodes(w.db); stop();
  const rows = await w.db.q(`select valid_from, valid_to, status from ams_ref_cost_center where cost_center = '0000001040' order by valid_to`);
  assert.deepEqual(rows, [
    { valid_from: '2017-01-01', valid_to: '2028-06-30', status: 'ใช้อยู่' },
    { valid_from: '2028-07-01', valid_to: '9999-12-31', status: 'ใช้อยู่' }]);
});
test('rooms: 8 characters, no second name for the same room unless somebody insists', async () => {
  const admin = await w.as('ams.admin'), weld = { plant: '1000', location: 'WELD' };
  const add = async (room: string, more = {}) => (await admin.post('/rooms', { ...weld, room, ...more })).body;
  assert.deepEqual(await add(' w-03 '), { room: 'W-03' });
  assert.equal((await add('W-03')).error, 'room_exists');
  for (const similar of ['W03', 'W 3', 'W-3', 'WO3', 'w_03'])
    assert.deepEqual(await add(similar), { error: 'room_similar', detail: { room: 'W-03' } }, similar);
  assert.deepEqual(await add('W-13'), { room: 'W-13' });
  assert.deepEqual(await add('W-3', { sure: true }), { room: 'W-3' });
  assert.equal((await add('')).error, 'room_length'); assert.equal((await add('WELDING-1')).error, 'room_length');
  assert.equal((await admin.post('/rooms', { plant: '1100', location: 'WELD', room: 'A' })).status, 404, 'WELD belongs to plant 1000');
  const [a, b] = await Promise.all([add('W-20'), add('W20')]);
  assert.deepEqual([a.error, b.error].filter(Boolean), ['room_similar'], 'two people at once');
  assert.equal((await admin.get('/rooms')).body.find((r: any) => r.room === 'W-01').items, 2);
});

test('events for the screen: by day and kind, and no amounts for the administrator', async () => {
  setNow('2028-01-01T08:00:00+07:00');
  const accounting = await w.as('acc.asset'), ask = async (q: string) => (await accounting.get('/events?' + q)).body;
  const january = await ask('from=2027-01-13&to=2027-01-31');
  assert.equal(january.total, 3);
  const [ups, old, compressor]: SapEventRow[] = january.events;
  assert.deepEqual([ups.kind, ups.to, ups.amount, ups.items, ups.itemId], ['ทะเบียนใหม่', '000000200015-0000', '108000.00', 0, null]);
  assert.deepEqual([old.description, old.items, old.itemId], ['UPS 10 kVA', 1, 'M-000047']);
  assert.equal(compressor.foundAt.slice(0, 13), '2027-01-20T22');                  // 05:00 of the 21st in Thailand
  assert.equal((await ask('kind=' + encodeURIComponent('ผู้ถือครองเปลี่ยน'))).total, 1);
  assert.equal((await ask('from=2027-02-30&page=x')).events.length, (await ask('')).events.length, 'a day that does not exist');
  const chairs = (await ask('from=2027-01-12&to=2027-01-12')).events.find((e: SapEventRow) => e.assetNo === '000000500003');
  assert.deepEqual([chairs.items, chairs.itemId], [50, null]);
  const seen: SapEventRow[] = (await (await w.as('ams.admin')).get('/events')).body.events;
  assert.ok(seen.length > 10); assert.ok(seen.every(e => !('amount' in e)));
});
test('who may do what', async () => {
  const may = async (user: string, method: 'get' | 'post', path: string, body = {}) => (await (await w.as(user))[method](path, body as any)).status;
  for (const path of ['/sync', '/events']) assert.deepEqual([await may('weld.keeper', 'get', path), await may('auditor', 'get', path)], [403, 200]);
  assert.equal(await may('acc.asset', 'post', '/sync'), 403);
  for (const path of ['/codes', '/rooms'])
    assert.deepEqual([await may('acc.asset', 'get', path), await may('auditor', 'get', path)], [403, 200]);
  assert.equal(await may('weld.keeper', 'post', '/rooms', { plant: '1000', location: 'WELD', room: 'X' }), 403);
  assert.equal(await may('press.keeper', 'post', '/items/M-000012/refresh'), 403, 'not his area');
  assert.equal(await may('weld.keeper', 'post', '/items/M-999999/refresh'), 404);
  await w.db.q(`update ams_sap_link set valid_to = '2027-12-31' where item_id = 'M-000030'`);
  assert.equal((await (await w.as('office.keeper')).post('/items/M-000030/refresh')).body.error, 'sync_no_number');
});

test('the clock: due from 05:00, caught up after a restart, not twice, and again only when SAP was not there', async () => {
  const at = async (time: string, mode: 'master' | 'codes' = 'master') => { setNow(`2028-02-01T${time}:00+07:00`); return due(w.db, mode); };
  await sim('day', { date: '2028-01-31' });
  assert.equal(await at('04:59'), false);
  assert.equal(await at('05:00'), true);
  assert.equal(await at('09:40'), true, 'AMS was off at 05:00');
  await tick(w.db);
  assert.deepEqual([await at('09:41'), await at('09:41', 'codes')], [false, false]);
  await tick(w.db);
  assert.equal((await w.db.one(`select count(*)::int as n from ams_sync_log where mode = 'master' and started_at > '2028-01-31T22:00:00Z'`))!.n, 1);

  setNow('2028-02-02T05:00:00+07:00');
  await sim('down', { on: true }); await tick(w.db); await sim('down', { on: false });
  assert.equal(await due(w.db, 'master'), false);
  setNow('2028-02-02T06:00:30+07:00');
  assert.equal(await due(w.db, 'master'), true, 'an hour later SAP is asked again');
  await tick(w.db);
  assert.equal(await due(w.db, 'master'), false);
});
test('AMS was stopped in the middle of the reading: at the next start it reads again at once', async () => {
  setNow('2028-02-03T05:00:05+07:00');
  const left = await openRun(w.db, 'master');
  setNow('2028-02-03T05:01:00+07:00');
  const stop = start(w.db), read = `select error from ams_sync_log where mode = 'master' and run_id > $1 and finished_at is not null`;
  for (let i = 0; i < 100 && !await w.db.one(read, [left.runId]); i++) await new Promise(ok => setTimeout(ok, 50));
  stop();
  assert.deepEqual(await w.db.one(read, [left.runId]), { error: null });
  assert.equal((await w.db.one('select error from ams_sync_log where run_id = $1', [left.runId]))!.error, 'sync_crashed');
});
test('the list of what waits too long', async () => {
  assert.equal(workingDay('2027-01-31', 5), '2027-02-05');
  assert.equal(workingDay('2026-12-31', 5), '2027-01-07');
  await w.db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on) values
    ('RQ-2028-0001', 'ย้ายที่', 'รออนุมัติ', 'x', 'weld.keeper', '2028-01-20'),
    ('RQ-2028-0002', 'ย้ายที่', 'รออนุมัติ', 'x', 'weld.keeper', '2028-02-01')`);
  const list = await overdue(w.db), of = (title: string) => list.find(o => o.title.includes(title));
  assert.deepEqual([of('หัวหน้าแผนกยังไม่ตอบ')!.count, of('หัวหน้าแผนกยังไม่ตอบ')!.since!.slice(0, 10)], [1, '2028-01-20']);
  assert.deepEqual([of('12/2026')!.who, of('รอเปิดใช้')!.count], ['บัญชีสินทรัพย์', 1]);
  assert.equal(of('ไม่สำเร็จ'), undefined, 'the newest run was good');
  assert.ok(of('ยังไม่มีของใน AMS')!.count > 0);
});
