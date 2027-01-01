// The round of the handbook in small: 14 items in four areas, three counters, one item in the
// wrong place, two missing, one without a label. Every test goes on where the one before stopped.
import assert from 'node:assert/strict';
import { randomUUID } from 'node:crypto';
import { after, before, test } from 'node:test';
import { judge, roomMatters } from '../shared/count.ts';
import { COUNT_FILE, type CountAnswer, type CountScan } from '../shared/types.ts';
import { loadUser } from '../server/auth.ts';
import { setNow } from '../server/clock.ts';
import { approve, cancel, createRequest, postRetirement } from '../server/requests.ts';
import { routes } from '../server/routes/count.ts';
import { assetKey } from '../story/seed.ts';
import { PDF, PHOTO, world } from './world.ts';

const NO = 'CR-2027-01';
const at = (day: string, time: string) => `2027-11-${day}T${time}:00+07:00`;
let w: Awaited<ReturnType<typeof world>>;
type Person = Awaited<ReturnType<typeof w.as>>;
let sessions = new Map<string, Promise<Person>>();
/** A user who logs in again whenever the clock has moved, because a session lasts one shift. */
const person = (id: string): Person => {
  const now = () => sessions.get(id) ?? sessions.set(id, w.as(id)).get(id)!;
  return { get: async p => (await now()).get(p), post: async (p, b, t) => (await now()).post(p, b, t) };
};
const clock = (day: string, time: string) => {
  setNow(at(day, time));
  sessions = new Map();
};
const [acc, a, b, c, office, weld, holder] = [
  'acc.asset',
  'count.a',
  'count.b',
  'count.c',
  'office.keeper',
  'weld.keeper',
  'staff.074',
].map(person);

before(async () => {
  w = await world(routes, at('15', '09:00'));
  await november();
});
after(() => w.stop());

/** What happened since January, as far as the count needs it. */
async function november() {
  const { q } = w.db;
  // five chairs are enough
  await q(`update ams_item set status = 'ตัดออกแล้ว' where item_id in ('M-000005', 'M-000041') or item_id > 'M-000105'`);
  await q(`update ams_item set plant = '1100', location = 'WH01' where item_id = 'M-000031'`); // the forklift went to Bangna
  await q(`update ams_item set holder_no = '10000074' where item_id = 'M-000045'`);
  await q(
    `insert into ams_item (item_id, tag_no, name, serial_no, status, plant, location, room)
     values ('M-000014', 'TC-MC-0014', 'เครื่องอัดลม 15 kW', 'AC15-2701-442', 'พร้อมใช้', '1000', 'WELD', 'W-01')`,
  );
  await q(`insert into ams_sap_link values ('M-000014', '1000', '000000200013', '0000', '2027-01-20', null, 'ซื้อเข้า')`);
  for (const [no, cost] of [
    ['200012-0', '1010'],
    ['200013-0', '1010'],
    ['200007-0', '1010'],
    ['500003-0', '1040'],
    ['310004-0', '1040'],
  ]) {
    const k = assetKey(no);
    await q(
      `insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date,
                                  asset_class, description, cost_center, apc, nbv, read_at)
             values ($1, $2, $3, '01', 'plan', '2027-12-31', '00002000', '-', $4, 0, 0, '2027-11-15T05:00:00+07:00')`,
      [k.companyCode, k.assetNo, k.subNo, cost.padStart(10, '0')],
    );
  }
}
const scan = (
  tagNo: string | null,
  location: string,
  room: string | null,
  countedAt: string,
  more: Partial<CountScan> = {},
): CountScan => ({
  lineId: randomUUID(),
  roundNo: NO,
  itemId: null,
  tagNo,
  location,
  room,
  condition: 'ใช้งานอยู่',
  method: 'สแกน',
  countedAt,
  ...more,
});
const send = async (who: Person, ...lines: CountScan[]): Promise<CountAnswer[]> => {
  const { status, body } = await who.post(`/rounds/${NO}/lines`, { lines });
  assert.equal(status, 200, JSON.stringify(body));
  return body;
};
const view = async () => (await acc.get(`/rounds/${NO}`)).body;
const statusOf = async (id: string) => (await w.db.one('select status from ams_item where item_id = $1', [id]))!.status;

test('the room counts for a machine, only the area for a chair and for things without a room', () => {
  const machine = { location: 'WELD', room: 'W-01', roomMatters: roomMatters('W-01', 1) };
  assert.equal(judge(machine, { location: 'WELD', room: 'W-01' }), 'ตรง');
  assert.equal(judge(machine, { location: 'WELD', room: 'W-02' }), 'ผิดที่');
  const chair = { location: 'OFFICE', room: 'B-201', roomMatters: roomMatters('B-201', 50) };
  assert.equal(judge(chair, { location: 'OFFICE', room: null }), 'ตรง');
  assert.equal(judge(chair, { location: 'WELD', room: 'W-01' }), 'ผิดที่');
  assert.equal(
    judge({ location: 'OFFICE', room: null, roomMatters: roomMatters(null, 1) }, { location: 'OFFICE', room: 'B-201' }),
    'ตรง',
  );
  assert.equal(judge(undefined, { location: 'WELD', room: 'W-01' }), 'นอกทะเบียน');
});

const areas = [
  { location: 'WELD', counters: ['count.a', 'count.b'] },
  { location: 'PRESS', counters: ['count.b', 'count.c'] },
  { location: 'PAINT', counters: ['count.a', 'count.c'] },
  { location: 'OFFICE', counters: ['count.a', 'count.b', 'count.c'] },
];
test('accounting opens one round for a plant and can change it until it starts', async () => {
  assert.equal((await a.post('/rounds', { plant: '1000', areas })).body.error, 'no_right');
  assert.equal(
    (await acc.post('/rounds', { plant: '1000', areas: [{ location: 'WELD', counters: [] }] })).body.error,
    'area_no_counter',
  );
  assert.deepEqual((await acc.post('/rounds', { plant: '1000', areas: areas.slice(0, 2) })).body, { roundNo: NO });
  assert.equal((await acc.post('/rounds', { plant: '1000', areas })).body.error, 'round_open');
  assert.equal((await a.post(`/rounds/${NO}/lines`, { lines: [] })).body.error, 'round_not_started');
  assert.equal((await acc.post(`/rounds/${NO}/start`)).body.error, 'items_without_area'); // nobody would go to the office
  assert.equal((await acc.post('/rounds', { plant: '1000', roundNo: NO, areas })).status, 200);
  assert.deepEqual([(await view()).status, (await view()).expected], ['เตรียม', 0]);
});
test('the start locks a copy: no building, nothing retired, nothing of another plant', async () => {
  clock('24', '17:00');
  assert.equal((await acc.post(`/rounds/${NO}/start`)).status, 200);
  assert.equal((await acc.post(`/rounds/${NO}/start`)).body.error, 'round_counting');
  const v = await view();
  assert.deepEqual(
    v.areas.map((x: any) => [x.location, x.expected]),
    [
      ['OFFICE', 8],
      ['PAINT', 0],
      ['PRESS', 4],
      ['WELD', 2],
    ],
  );
  await w.db.q(`update ams_item set room = 'W-02' where item_id = 'M-000012'`); // somebody edits AMS during the count
  const list = (await a.get(`/rounds/${NO}/list`)).body;
  assert.equal(list.items.find((i: any) => i.itemId === 'M-000012').room, 'W-01');
  assert.equal(list.serverTime.slice(0, 16), '2027-11-24T10:00');
  assert.ok(!/apc|nbv|amount|ราคา/.test(JSON.stringify(list)), 'no amounts on the phone');
  assert.equal((await person('staff.061').get(`/rounds/${NO}/list`)).body.error, 'not_counter');
});

test('the server decides the result, and the same line sent twice is stored once', async () => {
  clock('25', '10:10');
  const line = scan('TC-MC-0012', 'WELD', 'W-01', at('25', '10:01'));
  assert.deepEqual(await send(a, line), [{ lineId: line.lineId, result: 'ตรง', hint: null }]);
  assert.deepEqual(
    await send(a, line, line),
    [1, 2].map(() => ({ lineId: line.lineId, result: 'ตรง', hint: null })),
  );
  await Promise.all([send(a, line), send(a, line)]);  // two tabs of the browser at the same moment
  assert.equal((await w.db.q('select 1 from ams_count_line')).length, 1);
  assert.equal((await send(b, line))[0].refused, 'line_bad'); // the line of somebody else
});
test('only counters of the area, only complete lines, and one bad line does not stop the others', async () => {
  const [wrongArea, noWay, good] = await send(
    c,
    scan('TC-MC-0014', 'WELD', 'W-01', at('25', '10:02')),
    scan('TC-MC-0007', 'PRESS', 'P-01', 'yesterday'),
    scan('TC-MC-0007', 'PRESS', 'P-01', at('25', '10:03')),
  );
  assert.deepEqual([wrongArea.refused, noWay.refused, good.result], ['not_counter', 'line_bad', 'ตรง']);
  assert.equal((await send(weld, scan('TC-MC-0014', 'WELD', 'W-01', at('25', '10:02'))))[0].refused, 'not_counter');
  assert.equal((await send(a, scan('TC-MC-0012', 'WH01', null, at('25', '10:02'))))[0].refused, 'area_unknown');
  assert.equal((await send(a, scan('TC-BD-0001', 'WELD', null, at('25', '10:02'))))[0].refused, 'count_building');
});
test('scanned in the wrong room: scan again in the right one, the newest line counts whatever comes first', async () => {
  const wrong = scan('TC-MC-0008', 'PRESS', 'P-01', at('25', '10:04'));
  const right = scan('TC-MC-0008', 'PRESS', 'P-02', at('25', '10:06'));
  assert.equal((await send(b, right))[0].result, 'ตรง');
  assert.equal((await send(b, wrong))[0].result, 'ผิดที่'); // the older line arrives later
  assert.equal((await view()).totals['ผิดที่'], 0);
});
test('a tag outside the list says where it comes from', async () => {
  const [bangna, sold, reserved, never] = await send(
    a,
    scan('TC-VH-0005', 'WELD', null, at('25', '10:07')),
    scan('TC-MC-0005', 'WELD', 'W-01', at('25', '10:07')),
    scan('TC-MC-0013', 'WELD', 'W-01', at('25', '10:08')),
    scan('TC-MC-7777', 'WELD', 'W-01', at('25', '10:08')),
  );
  assert.deepEqual(
    [bangna, sold, reserved, never].map(x => [x.result, x.hint]),
    [
      ['นอกทะเบียน', 'count_other_plant'],
      ['นอกทะเบียน', 'count_retired'],
      ['นอกทะเบียน', 'tag_reserved'],
      ['นอกทะเบียน', 'tag_unknown'],
    ],
  );
  const again = await send(a, scan('TC-MC-7777', 'WELD', 'W-01', at('25', '10:09')));
  assert.equal(again[0].result, 'นอกทะเบียน');
  assert.equal((await view()).totals['นอกทะเบียน'], 4, 'the same unknown label is one thing');
});
test('a time that cannot be true is not used: the moment the line arrived takes its place', async () => {
  const fast = scan('TC-MC-0009', 'PRESS', 'P-02', at('25', '13:00'));
  const slow = scan('TC-MC-0006', 'PRESS', 'P-01', '2027-11-20T08:00:00+07:00');
  await send(b, fast, slow);
  const times = await w.db.q('select counted_at from ams_count_line where line_id = any($1)', [[fast.lineId, slow.lineId]]);
  assert.deepEqual(times.map(t => t.counted_at.slice(0, 13)), ['2027-11-25T03', '2027-11-25T03'], 'neither 13:00 nor before the lock');
});

let grinder: CountScan;
test('an area waits for the last phone, and pressing twice changes nothing', async () => {
  const [phoneA, phoneB] = [randomUUID(), randomUUID()];
  grinder = scan(null, 'WELD', 'W-01', at('25', '10:05'), { method: 'รูป', note: 'เครื่องเจียร' });
  await send(a, grinder);
  await b.post(`/rounds/${NO}/phone`, { phoneId: phoneB, location: 'WELD', waiting: 2, done: false });
  clock('25', '11:00');
  const first = (await a.post(`/rounds/${NO}/areas/WELD/finish`, { phoneId: phoneA })).body;
  assert.deepEqual([first.finished, first.waitingFor[0].name, first.waitingFor[0].waiting], [false, 'คนนับ ข', 2]);
  assert.equal((await c.post(`/rounds/${NO}/areas/WELD/finish`)).body.error, 'not_counter');
  const done = { finished: true, waitingFor: [], unheard: [] };
  assert.deepEqual((await b.post(`/rounds/${NO}/areas/WELD/finish`, { phoneId: phoneB })).body, done);
  assert.deepEqual((await a.post(`/rounds/${NO}/areas/WELD/finish`, { phoneId: phoneA })).body, done);
});
test('the machine from WELD turns up in PAINT: not a recount, although WELD is finished', async () => {
  clock('25', '14:30');
  assert.equal((await send(a, scan('TC-MC-0014', 'PAINT', 'PT-01', at('25', '14:20'))))[0].result, 'ผิดที่');
  assert.equal(
    (await view()).areas.find((x: any) => x.location === 'WELD').totals['ผิดที่'],
    1,
    'it counts for the area of the list',
  );
});
test('after the area is finished the same person cannot count again, but a late line of before still counts', async () => {
  const early = scan('TC-MC-0012', 'WELD', 'W-01', at('25', '10:30'));
  assert.equal((await send(a, scan('TC-MC-0012', 'WELD', 'W-01', at('25', '14:00'))))[0].refused, 'same_counter');
  assert.equal((await send(a, early))[0].refused, 'same_counter', 'his phone has said that it holds nothing');
  await w.db.q(`update ams_count_phone set waiting = 1 where user_id = 'count.a'`);
  assert.equal((await send(a, early))[0].result, 'ตรง');
  await w.db.q(`update ams_count_phone set waiting = 0 where user_id = 'count.a'`);
});

test('when the last area is finished, what nobody saw is หาไม่เจอ', async () => {
  await a.post(`/rounds/${NO}/areas/PAINT/finish`);
  await b.post(`/rounds/${NO}/areas/PRESS/finish`);
  clock('26', '16:30');
  await send(
    c,
    scan('TC-VH-0004', 'OFFICE', null, at('26', '09:00')),
    scan('TC-IT-0017', 'OFFICE', 'B-201', at('26', '09:05')),
    ...[101, 102, 103].map(n => scan(`TC-FN-0${n}`, 'OFFICE', null, at('26', '09:10'))),
  );
  assert.equal(await statusOf('M-000045'), 'พร้อมใช้', 'not scanned yet is not the same as missing');
  clock('26', '16:40');
  await c.post(`/rounds/${NO}/areas/OFFICE/finish`);
  const v = await view();
  assert.deepEqual([v.status, v.totals], ['ตามของ', { ตรง: 10, ผิดที่: 1, หาไม่เจอ: 3, นอกทะเบียน: 5 }]);
  assert.equal(await statusOf('M-000045'), 'หาไม่เจอ');
  assert.equal((await w.db.one(`select counted_by from ams_count_line where item_id = 'M-000045'`))!.counted_by, 'count.c');
  assert.deepEqual(
    v.follow.filter((f: any) => f.result === 'หาไม่เจอ').map((f: any) => [f.who, f.due]),
    [1, 2, 3].map(() => ['ผู้ดูแลอาคารสำนักงาน', '2027-11-30']),
  );
});
test('a line that was still on a phone finds the item after all, although it was counted earlier', async () => {
  clock('26', '17:00');
  assert.equal((await send(b, scan('TC-FN-0104', 'OFFICE', 'B-201', at('26', '09:20'))))[0].result, 'ตรง');
  assert.equal((await view()).totals['หาไม่เจอ'], 2);
  assert.equal(await statusOf('M-000104'), 'พร้อมใช้');
});

const missing = async (id: string) => (await view()).follow.find((f: any) => f.itemId === id);
test('the holder sends a photo, the keeper checks it and counts again', async () => {
  clock('29', '10:30');
  const { lineId } = await missing('M-000045');
  const key = randomUUID();
  const recount = scan(null, 'OFFICE', null, at('29', '10:30'), {
    itemId: 'M-000045',
    location: null,
    method: 'รูป',
    recountOf: lineId,
  });
  assert.equal((await send(office, recount))[0].refused, 'no_photo', 'a telephone call is no evidence');

  assert.equal((await holder.get('/count')).body.held[0].lineId, lineId);
  const path = `/lines/${lineId}/files?key=${key}&kind=${encodeURIComponent(COUNT_FILE.holder)}`;
  assert.equal((await person('staff.061').post(path, PHOTO, 'image/jpeg')).body.error, 'not_follower');
  const [one, two] = [await holder.post(path, PHOTO, 'image/jpeg'), await holder.post(path, PHOTO, 'image/jpeg')];
  assert.equal(one.body.fileId, two.body.fileId, 'the same photo twice is one file');

  assert.equal((await send(weld, recount))[0].refused, 'not_follower');
  assert.equal((await send(office, recount))[0].result, 'ตรง');
  assert.equal(await statusOf('M-000045'), 'พร้อมใช้', 'the status of the lock is back');
  assert.equal(
    (await w.db.one('select recount_of from ams_count_line where line_id = $1', [recount.lineId]))!.recount_of,
    lineId,
  );
});

const head = (user: string, location: string) => person(user).post(`/rounds/${NO}/areas/${location}/sign`);
test('too early to close: the answer says what is missing', async () => {
  const r = await acc.post(`/rounds/${NO}/close`);
  assert.deepEqual(
    [r.status, r.body],
    [409, { error: 'round_not_ready', detail: { noResult: 0, open: 7, unsigned: ['OFFICE', 'PAINT', 'PRESS', 'WELD'], phones: [] } }],
  );
  assert.equal((await head('office.head', 'PRESS')).body.error, 'not_your_area_to_sign');
  assert.equal((await head('office.head', 'OFFICE')).body.error, 'area_open');
});
test('every line gets its answer: a request, the owner, or an item of its own', async () => {
  const user = async (id: string) => (await loadUser(w.db, id))!;
  const lost = await createRequest(w.db, await user('office.keeper'), {
    type: 'ตัดออก',
    reason: 'หาย ค้นทุกห้องแล้ว',
    itemIds: ['M-000105'],
  });
  assert.deepEqual(
    [(await missing('M-000105')).answer, (await missing('M-000105')).request.requestNo],
    [null, lost],
    'asked is not approved',
  );
  await approve(w.db, await user('office.head'), lost);
  assert.equal((await missing('M-000105')).answer, `${lost} อนุมัติแล้ว`);
  const move = await createRequest(w.db, await user('weld.keeper'), {
    type: 'ย้ายที่',
    reason: 'ตรวจนับเจอที่พื้นที่พ่นสี',
    itemIds: ['M-000014'],
    to: { location: 'PAINT', room: 'PT-01' },
  });
  await approve(w.db, await user('prod.head'), move);
  await w.db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on, approved_by, approved_on)
                values ('RQ-3', 'เปลี่ยน cost center', 'รอบัญชี', 'รถยกอยู่ที่ระยองจริง',
                        'press.keeper', '2027-11-29', 'prod.head', '2027-11-29')`);
  await w.db.q(`insert into ams_request_item (request_no, item_id) values ('RQ-3', 'M-000031')`);

  const open = (await view()).follow.filter((f: any) => !f.answer);
  assert.deepEqual(
    open.map((f: any) => [f.name, f.who]),
    [
      ['เครื่องเจียร', 'บัญชีสินทรัพย์'],
      ['ชุดเชื่อม MIG', 'บัญชีสินทรัพย์'],
      ['ของที่มีป้ายแต่ไม่อยู่ในระบบ', 'บัญชีสินทรัพย์'],
      ['ของที่มีป้ายแต่ไม่อยู่ในระบบ', 'บัญชีสินทรัพย์'],
    ],
  );
  for (const f of open.slice(1))
    await acc.post(
      `/lines/${f.lineId}/files?kind=${encodeURIComponent(COUNT_FILE.returned)}`,
      PDF,
      'application/pdf',
    );
  assert.equal(
    (
      await a.post(
        `/lines/${open[0].lineId}/files?kind=${encodeURIComponent(COUNT_FILE.returned)}`,
        PDF,
        'application/pdf',
      )
    ).body.error,
    'not_follower',
  );

  // accounting found the invoice of the grinder: it becomes an item, gets a label, and the keeper scans it
  await w.db.q(
    `insert into ams_tag values ('TC-MC-0015', 'เครื่องเจียร', 'weld.keeper', '2027-11-30T09:00:00+07:00', null, null)`,
  );
  await w.db.q(
    `insert into ams_item (item_id, tag_no, name, status, plant, location, room, no_sap_reason)
     values ('M-000200', 'TC-MC-0015', 'เครื่องเจียร', 'พร้อมใช้', '1000', 'WELD', 'W-01', 'ลงเป็นค่าใช้จ่าย')`,
  );
  clock('30', '11:00');
  assert.equal(
    (await send(weld, scan('TC-MC-0015', 'WELD', 'W-01', at('30', '11:00'), { recountOf: grinder.lineId })))[0].hint,
    'count_new_item',
  );
  const v = await view();
  assert.deepEqual([v.missing.open, v.totals['นอกทะเบียน']], [0, 5], 'the grinder is still one thing');
});
test('a signature is for the result the head has seen, and comes off when the result changes', async () => {
  for (const [who, area] of [
    ['prod.head', 'WELD'],
    ['prod.head', 'PRESS'],
    ['prod.head', 'PAINT'],
    ['office.head', 'OFFICE'],
  ])
    assert.equal((await head(who, area)).status, 200);
  assert.deepEqual((await view()).missing.unsigned, []);
  await send(office, scan('TC-FN-0105', 'OFFICE', 'B-201', at('30', '11:30')));
  assert.deepEqual((await view()).missing.unsigned, ['OFFICE']);
});
test('seen after it was written off: nobody can post or sign until the request is withdrawn', async () => {
  const found = await missing('M-000105');
  assert.deepEqual([found.result, found.answer], ['ตรง', null]);
  assert.match(found.why, /ตัดออก/);
  assert.equal((await head('office.head', 'OFFICE')).body.error, 'area_open');
  const user = async (id: string) => (await loadUser(w.db, id))!, no = found.request.requestNo;
  const posting = { sapDocNo: '100000289', fiscalYear: 2027, effectiveOn: '2027-11-30' };
  await assert.rejects(postRetirement(w.db, await user('acc.asset'), no, posting), { code: 'request_item_seen' });
  await cancel(w.db, await user('office.keeper'), no);
  assert.equal(await statusOf('M-000105'), 'พร้อมใช้', 'the status of the lock, not หาไม่เจอ');
  assert.equal(await missing('M-000105'), undefined);
  assert.equal((await head('office.head', 'OFFICE')).status, 200);
});
test('closing sends one date for each SAP number: the last day it was really seen', async () => {
  setNow('2027-12-01T15:00:00+07:00');
  sessions = new Map();
  await w.db.q(`delete from ams_outbox`);
  assert.equal((await a.post(`/rounds/${NO}/close`)).body.error, 'no_right');
  assert.equal((await acc.post(`/rounds/${NO}/close`)).status, 200);
  assert.equal((await acc.post(`/rounds/${NO}/close`)).body.error, 'round_closed');
  const sent = await w.db.q('select kind, asset_no, payload from ams_outbox order by asset_no');
  assert.ok(sent.every(m => m.kind === 'ผลตรวจนับ' && m.payload.count_note === NO));
  assert.deepEqual(
    sent.map(m => [m.asset_no.replace(/^0+/, ''), m.payload.counted_on]),
    [
      ['200006', '2027-11-25'],
      ['200007', '2027-11-25'],
      ['200008', '2027-11-25'],
      ['200009', '2027-11-25'],
      ['200012', '2027-11-25'],
      ['200013', '2027-11-25'],
      ['200015', '2027-11-26'],
      ['310004', '2027-11-26'],
      ['320015', '2027-11-29'],
      ['500003', '2027-11-30'],
    ],
  );
  assert.equal(
    (await a.post(`/rounds/${NO}/lines`, { lines: [scan('TC-MC-0012', 'WELD', 'W-01', at('25', '10:00'))] })).body.error,
    'round_closed',
  );
  assert.ok((await person('auditor').get(`/rounds/${NO}/lines`)).body.length >= 14);
});
