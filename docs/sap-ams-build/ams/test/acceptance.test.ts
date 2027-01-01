// The acceptance tests of the asset accounting handbook, chapter 24: the year
// 2027 of the sample company, played by the story through the functions of the
// screens, and looked at through the API with the rights of the people who ask.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { migrate, openDb } from '../server/db.ts';
import { routes } from '../server/routes/index.ts';
import { closeMonth, morning, people } from '../story/helpers.ts';
import { play } from '../story/scenes.ts';
import { itemId } from '../story/seed.ts';
import { world } from './world.ts';

let sapProcess: ChildProcess, w: Awaited<ReturnType<typeof world>>, scene = 'golive';

before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'],
    { cwd: join(import.meta.dirname, '..'), env: { ...process.env, SAP_PORT: '0' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  process.env.SAP_URL = `http://127.0.0.1:${port}`;
  w = await world(routes);
});
after(async () => { sapProcess.removeAllListeners('exit'); sapProcess.kill(); await w.stop(); });

/** Lets the story go on to a scene. */
async function goTo(next: string) { await play(w.db, next, scene); scene = next; }
/** What this user gets from a page of the API. */
const ask = async (user: string, path: string) => {
  const { status, body } = await (await w.as(user)).get(path);
  assert.equal(status, 200, `${user} ${path}: ${JSON.stringify(body)}`);
  return body;
};
/** The rows SAP itself has about an asset. */
const inSap = async (asset: string) => (await fetch(`${process.env.SAP_URL}/sim/state`,
  { method: 'POST', body: JSON.stringify({ asset }) })).json() as Promise<Record<string, any[]>>;
const intervals = async (asset: string) => (await inSap(asset)).anlz
  .map(r => [r.adatu, r.bdatu, r.stort.trim(), r.raumn.trim(), r.pernr]).sort();
const links = (n: number) => w.db.q(
  `select ltrim(asset_no, '0') || '-' || sub_no::int as no, valid_from, valid_to from ams_sap_link where item_id = $1 order by 2`,
  [itemId(n)]).then(rows => rows.map(r => [r.no, r.valid_from, r.valid_to]));
const linkedOn = async (day: string) => (await w.db.one(
  `select count(distinct item_id)::int as things, count(distinct (asset_no, sub_no))::int as numbers from ams_sap_link
   where valid_from <= $1 and (valid_to is null or valid_to >= $1)`, [day]))!;
const posted = async (day: string, asset = '') => (await w.db.one(
  `select count(*) filter (where apc <> 0)::int as assets, sum(apc) as apc, sum(nbv) as nbv, sum(period_dep) as dep
   from ams_sap_asset where value_type = 'posted' and value_date = $1 and ($2 = '' or asset_no || '-' || sub_no = $2)`,
  [day, asset]))!;

test('first load: 60 things and 11 numbers at the end of 2026, the same total as the report of accounting', async () => {
  await goTo('january');
  assert.deepEqual(await linkedOn('2026-12-31'), { things: 60, numbers: 11 });
  const { assets, apc, nbv } = await posted('2026-12-31');
  assert.deepEqual([assets, apc, nbv], [11, '44802000.00', '23017000.00']);
});

test('the compressor is in AMS from the day it arrived, not from the day it was ordered', async () => {
  const item = await ask('weld.keeper', '/items/M-000014');
  assert.deepEqual([item.receivedOn, item.tagNo, item.sap.tagNo, item.sap.assetNo],
    ['2027-01-20', 'TC-MC-0014', 'TC-MC-0014', '000000200013']);
  const tag = await w.db.one(`select reserved_at from ams_tag where tag_no = 'TC-MC-0014'`);
  assert.equal(tag!.reserved_at.slice(0, 10), '2027-01-05');
});

test('the UPS keeps its label and changes its number on the day of the transfer', async () => {
  assert.deepEqual(await links(47), [['200015-0', '2027-01-10', '2027-01-19'], ['320017-0', '2027-01-20', null]]);
  assert.equal((await inSap('200015-0')).anla[0].deakt, '20270120');
  assert.equal((await ask('office.keeper', '/tags/TC-IT-0017')).number.assetNo, '000000320017');
});

test('the notebook has a new holder in AMS and, with an interval of its own, in SAP', async () => {
  assert.equal((await ask('staff.074', '/items/M-000045')).holderNo, '10000074');
  assert.deepEqual(await intervals('320015-0'), [
    ['19000101', '20270131', 'OFFICE', 'B-201', '10000061'], ['20270201', '99991231', 'OFFICE', 'B-201', '10000074']]);
});

test('period 01/2027: 333,500 of depreciation, and the company is worth 24,771,500', async () => {
  assert.equal((await posted('2027-01-31')).dep, '333500.00');
  const { value } = await ask('acc.asset', '/items');
  assert.deepEqual([value.nbv, value.valueDate, value.valueType, value.numbers], ['24771500.00', '2027-01-31', 'posted', 14]);
  assert.deepEqual(await linkedOn('2027-01-31'), { things: 63, numbers: 14 });
});

test('a holder finds no amount, not even in the history or in the list, from which the Excel file is made', async () => {
  const holder = await w.as('staff.074');
  const pages = ['/items/M-000045', '/items/M-000045/history', '/items', '/items?q=TC-IT', '/tags/TC-IT-0015', '/todo'];
  for (const path of pages) {
    const { status, body } = await holder.get(path);
    assert.equal(status, 200);
    assert.doesNotMatch(JSON.stringify(body), /"(apc|nbv|amount|periodDep)"|36000|30000|29000/, path);
  }
  assert.deepEqual(await holder.get('/items/M-000045/values'), { status: 403, body: { error: 'item_no_money' } });
  assert.equal((await holder.get('/items/M-000012')).body.serialNo, undefined, 'of other things only the name');
  for (const path of ['/rounds', '/periods', '/outbox']) assert.equal((await holder.get(path)).status, 403, path);
});

test('the machine moves on 15 February, although SAP is locked first and then does not answer', async () => {
  await goTo('sent');
  assert.equal((await ask('weld.keeper', '/items/M-000012')).room, 'W-02');
  const message = await w.db.one(`select status, tries, effective_on from ams_outbox where request_no = 'RQ-2027-0015'`);
  assert.deepEqual({ ...message }, { status: 'ส่งแล้ว', tries: 3, effective_on: '2027-02-15' });
  assert.deepEqual(await intervals('200012-0'), [
    ['19000101', '20270214', 'WELD', 'W-01', '00000000'], ['20270215', '99991231', 'WELD', 'W-02', '00000000']]);
});

test('somebody types the old room into SAP: the next morning asks, and AMS keeps what is true', async () => {
  await goTo('conflict');
  const [open] = await ask('weld.keeper', '/conflicts');
  assert.deepEqual([open.status, open.about, open.ams, open.sap], ['รอดูของ', 'ที่ตั้ง', 'WELD / W-02', 'WELD / W-01']);
  assert.equal((await ask('weld.keeper', '/items/M-000012')).room, 'W-02');
  assert.ok((await ask('weld.keeper', '/todo')).some((t: any) => t.path === '/conflicts'));
});

test('after a look at the label SAP is corrected in the same interval, and the next morning closes the question', async () => {
  await goTo('resolved');
  const [closed] = await ask('weld.keeper', '/conflicts');
  assert.deepEqual([closed.status, closed.decision], ['ปิดแล้ว', 'AMS ถูก']);
  assert.deepEqual((await intervals('200012-0')).map(([from, , , room]) => [from, room]),
    [['19000101', 'W-01'], ['20270215', 'W-02']], 'no third interval');
});

test('period 06/2027: the sold machine has no costs any more, but the depreciation of its last month', async () => {
  await goTo('november');
  const june = await posted('2027-06-30');
  assert.deepEqual([june.apc, june.nbv, june.dep], ['48360000.00', '25022500.00', '368000.00']);
  assert.equal((await posted('2027-06-30', '000000200012-0000')).nbv, '1060000.00');
  const sold = await posted('2027-06-30', '000000200005-0000');
  assert.deepEqual([sold.apc, sold.dep], ['0.00', '10000.00']);
});

test('the forklift is in Bangna, and AMS has sent nothing about it', async () => {
  const item = await ask('wh.keeper', '/items/M-000031');
  assert.deepEqual([item.plant, item.location, item.sap.plant, item.sap.costCenter], ['1100', 'WH01', '1100', '0000001030']);
  assert.equal((await ask('acc.asset', '/requests/RQ-2027-0022')).status, 'เสร็จ');
  assert.equal(await w.db.one(`select 1 from ams_outbox where asset_no = '000000310005'`), undefined);
});

test('booth and oven are the same things under new numbers since the day they were ready', async () => {
  assert.deepEqual(await links(20), [['400005-0', '2027-03-02', '2027-06-14'], ['200020-0', '2027-06-15', null]]);
  assert.deepEqual(await links(21), [['400005-0', '2027-04-16', '2027-06-14'], ['200021-0', '2027-06-15', null]]);
  const booth = await ask('paint.keeper', '/items/M-000020');
  assert.deepEqual([booth.status, booth.readyOn], ['พร้อมใช้', '2027-06-15']);
  assert.deepEqual([(await posted('2027-06-30', '000000200020-0000')).apc, (await posted('2027-06-30', '000000200021-0000')).apc],
    ['900000.00', '600000.00']);
});

test('what was scrapped is closed on both sides, and its label is never used again', async () => {
  const press = await ask('prod.head', '/items/M-000006');
  assert.deepEqual([press.status, press.may.see, press.sap.costCenter, press.number.validTo],
    ['ตัดออกแล้ว', true, '0000001010', '2027-08-31'], 'the head of its department still finds it');
  assert.equal((await inSap('200006-0')).anla[0].deakt, '20270831');
  assert.deepEqual((await (await w.as('press.keeper')).get('/tags/TC-MC-0006')).body.status, 'ตัดออกแล้ว');
  assert.equal((await w.db.one(`select closed_on from ams_tag where tag_no = 'TC-MC-0006'`))!.closed_on, '2027-08-31');
});

const results = (r: any) => ['ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน'].map(k => r.totals[k]);
test('the count: 61 things, and after the last area 54, 1, 6 and 1', async () => {
  await goTo('counting');
  const start = await ask('acc.asset', '/rounds/CR-2027-01');
  assert.deepEqual(start.areas.map((a: any) => [a.location, a.expected]),
    [['OFFICE', 53], ['PAINT', 2], ['PRESS', 3], ['WELD', 3]]);
  await goTo('followup');
  const round = await ask('acc.asset', '/rounds/CR-2027-01');
  assert.deepEqual([round.status, round.expected, results(round)], ['ตามของ', 61, [54, 1, 6, 1]]);
  assert.deepEqual(round.areas.map((a: any) => [a.location, ...results(a)]),
    [['OFFICE', 47, 0, 6, 0], ['PAINT', 2, 0, 0, 0], ['PRESS', 3, 0, 0, 0], ['WELD', 2, 1, 0, 1]]);
  assert.equal(round.follow.filter((f: any) => !f.answer).length, 8);
  assert.deepEqual([...new Set(round.follow.map((f: any) => f.due))], ['2027-11-30']);
  const { may } = await ask('office.keeper', '/items/M-000112');
  assert.deepEqual([may.move, may.handOver, may.writeOff], [false, false, true], 'nobody can move what nobody finds');
});

test('at the close 55, 1, 5 and 1, and 12 numbers wait for SAP', async () => {
  await goTo('closed');
  const round = await ask('auditor', '/rounds/CR-2027-01');
  assert.deepEqual([round.status, results(round)], ['ปิดแล้ว', [55, 1, 5, 1]]);
  const waiting = await w.db.q(
    `select effective_on, count(*)::int as n from ams_outbox where status = 'รอส่ง' group by 1 order by 1`);
  assert.deepEqual(waiting.map(r => [r.effective_on, r.n]), [['2027-11-25', 8], ['2027-11-26', 3], ['2027-11-29', 1]]);
});

test('five of fifty chairs are gone: 45 things, 45 pieces in SAP, and the costs stand there once', async () => {
  const chairs = await ask('office.keeper', '/items?category=เก้าอี้&status=ยังไม่ตัดออก');
  assert.equal(chairs.total, 45);
  assert.equal((await ask('office.keeper', '/items?category=เก้าอี้&status=ตัดออกแล้ว')).total, 5);
  const { anla: [record] } = await inSap('500003-0');
  assert.deepEqual([Number(record.menge), record.deakt], [45, '00000000']);
  const { values } = await ask('office.keeper', '/items/M-000101/values');
  assert.equal(values.find((v: any) => v.valueType === 'plan').apc, '81000.00');
});

test('the request says how many chairs went, and does not mix them with what SAP has now', async () => {
  const request = await ask('acc.asset', '/requests/RQ-2027-0058');
  assert.deepEqual(request.numbers, [{ assetNo: '000000500003', subNo: '0000', items: 5, quantity: null }]);
});

test('the queue of 01.12.2027 15:15: 13 messages, 11 sent, one waits, one is refused', async () => {
  await goTo('closed-sent');
  const { rows, total, counts, lastRound } = await ask('ams.admin', '/outbox?from=2027-11-25&to=2027-12-01');
  assert.equal(total, 13);
  assert.deepEqual(counts, { 'ส่งแล้ว': 11, 'รอส่ง': 1, 'SAP ไม่รับ': 1 });
  assert.deepEqual(rows.slice(0, 2).map((r: any) => [r.assetNo, r.status, r.tries, r.sapMsg]),
    [['000000500003', 'SAP ไม่รับ', 1, 'AIST 001'], ['000000200009', 'รอส่ง', 2, 'AA 003']]);
  assert.equal(lastRound.slice(0, 16), '2027-12-01T08:15');         // 15:15 in Thailand
  const counted = await Promise.all(['200012-0', '320015-0', '200009-0'].map(async a => (await inSap(a)).anla[0]));
  assert.deepEqual(counted.map(r => [r.ivdat, r.invzu.trim()]),
    [['20271125', 'CR-2027-01'], ['20271129', 'CR-2027-01'], ['00000000', '']]);
});

test('the end of 2027: 59 things, 15 numbers, 48,075,000 of costs and 22,607,500 of value', async () => {
  const accountant = (await people(w.db))['acc.asset'];
  await closeMonth(w.db, accountant, '2027-12-03 14:30', [2027, 11], [150000, 157500, 40000, 4000, 2500]);
  await morning(w.db, '2028-01-03');
  // with the impairment of 240,000 for the press brake
  await closeMonth(w.db, accountant, '2028-01-05 14:30', [2027, 12], [150000, 397500, 40000, 4000, 2250]);
  assert.deepEqual(await linkedOn('2027-12-31'), { things: 59, numbers: 15 });
  const { assets, apc, nbv } = await posted('2027-12-31');
  assert.deepEqual([assets, apc, nbv], [15, '48075000.00', '22607500.00']);
});

test('without the simulated SAP the story says what to start', async () => {
  const url = process.env.SAP_URL;
  process.env.SAP_URL = 'http://127.0.0.1:9';
  await assert.rejects(play(w.db, 'firstread', 'golive'), /simulated SAP does not answer .*npm run mock-sap/);
  process.env.SAP_URL = url;
  await assert.rejects(play(w.db, 'golive'), /needs an empty database/);
  await assert.rejects(play(w.db, 'summer'), /There are: golive, firstread/);
});
test('the story begins again beside the same simulated SAP, which goes back to January as well', async () => {
  const db = await openDb();
  await migrate(db);
  await play(db, 'firstread');
  const reading = await db.one(`select read_count, error from ams_sync_log where mode = 'master'`);
  assert.deepEqual(reading, { read_count: 14, error: null });
  await db.close();
});
