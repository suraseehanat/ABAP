// What people change around a count: a round opened by mistake, a counter who is ill, evidence that
// is none, and requests that go on after the round is closed. Six items, one round, one test after the other.
import assert from 'node:assert/strict';
import { randomUUID } from 'node:crypto';
import { after, before, test } from 'node:test';
import { loadUser } from '../server/auth.ts';
import { setNow } from '../server/clock.ts';
import { approve, cancel, createRequest, postRetirement } from '../server/requests.ts';
import { routes } from '../server/routes/count.ts';
import { judge } from '../shared/count.ts';
import { COUNT_FILE, type CountFollow, type CountScan, type RoundView } from '../shared/types.ts';
import { PDF, PHOTO, world } from './world.ts';

const NO = 'CR-2027-01', at = (time: string, day = '11') => `2027-01-${day}T${time}:00+07:00`;
let w: Awaited<ReturnType<typeof world>>;
before(async () => {
  w = await world(routes, at('08:30'));
  await w.db.q(`update ams_item set status = 'ตัดออกแล้ว'
                where item_id not in ('M-000007', 'M-000012', 'M-000045', 'M-000047', 'M-000101', 'M-000102')`);
  await w.db.q(
    `insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                                cost_center, plant, apc, nbv, read_at)
     select company_code, asset_no, sub_no, '01', 'plan', '2027-12-31'::date, '00002000', 'x',
            case when max(location) = 'OFFICE' then '0000001040' else '0000001010' end, '1000', 1, 1, $1::timestamptz
     from ams_sap_link join ams_item using (item_id) group by 1, 2, 3`, [at('05:00')]);
});
after(() => w.stop());

const post = async (user: string, path: string, body: unknown = {}, type?: string) =>
  (await (await w.as(user)).post(path, body, type)).body;
const get = async (user: string, path = '') => (await (await w.as(user)).get(`/rounds/${NO}${path}`)).body;
const user = async (id: string) => (await loadUser(w.db, id))!;
const TAGS: Record<string, string> = {
  'M-000007': 'TC-MC-0007', 'M-000008': 'TC-MC-0008', 'M-000012': 'TC-MC-0012', 'M-000047': 'TC-IT-0017',
};
/** A scan, or without a place or a label what somebody says about a photo. */
const line = (itemId: string | null, place: string | null, time: string, note?: string): CountScan => {
  const [location = null, room = null] = place?.split(' ') ?? [], tagNo = (itemId && place && TAGS[itemId]) || null;
  return {
    lineId: randomUUID(), roundNo: NO, itemId, tagNo, location, room, condition: null, method: tagNo ? 'สแกน' : 'รูป',
    countedAt: at(time), note,
  };
};
const send = async (who: string, l: CountScan) => {
  setNow(l.countedAt);
  const [answer] = await post(who, `/rounds/${NO}/lines`, { lines: [l] });
  return answer.refused ?? answer.result;
};
const attach = (who: string, lineId: string, kind: string, file = PHOTO, mime = 'image/jpeg') =>
  post(who, `/lines/${lineId}/files?kind=${encodeURIComponent(kind)}`, file, mime);
const follow = async (who: string, itemId: string): Promise<CountFollow> =>
  ((await get(who)) as RoundView).follow.find(f => f.itemId === itemId)!;
const area = async (location: string) => ((await get('acc.asset')) as RoundView).areas.find(a => a.location === location)!;

const AREAS = [
  { location: 'WELD', counters: ['count.a', 'count.b'] }, { location: 'PRESS', counters: ['count.a', 'count.b'] },
  { location: 'OFFICE', counters: ['count.c'] },
];
test('a round opened by mistake can be deleted until it starts, and its plant is free again', async () => {
  await post('acc.asset', '/rounds', { plant: '1000', areas: AREAS.slice(0, 1) });
  assert.equal((await post('prod.head', `/rounds/${NO}/delete`)).error, 'no_right');
  assert.deepEqual(await post('acc.asset', `/rounds/${NO}/delete`), {});
  assert.equal((await get('acc.asset')).error, 'round_unknown');
  assert.equal((await post('acc.asset', `/rounds/${NO}/delete`)).error, 'round_unknown', 'pressed twice');
  assert.deepEqual(await post('acc.asset', '/rounds', { plant: '1000', areas: AREAS }), { roundNo: NO });
  assert.deepEqual(await post('acc.asset', `/rounds/${NO}/start`), {});
  assert.equal((await post('acc.asset', `/rounds/${NO}/delete`)).error, 'round_started');
  const trail = await w.db.q(`select old_value, new_value, changed_by from ams_audit where row_key = $1 order by changed_at`, [NO]);
  assert.deepEqual(trail[0], { old_value: 'เตรียม', new_value: null, changed_by: 'acc.asset' });
});

const counters = async (location: string, ids: unknown, who = 'acc.asset') =>
  post(who, `/rounds/${NO}/areas/${location}/counters`, { counters: ids });
const phones = { a: randomUUID(), b: randomUUID() };
const tell = (who: 'a' | 'b', location: string, waiting: number, done: boolean) =>
  post(`count.${who}`, `/rounds/${NO}/phone`, { phoneId: phones[who], location, waiting, done });
test('a counter is ill: accounting puts another one on the list of the area, also after the start', async () => {
  assert.equal((await counters('PRESS', ['count.c'], 'count.a')).error, 'no_right');
  assert.equal((await counters('PRESS', [])).error, 'area_no_counter');
  assert.equal((await counters('PRESS', 'count.c')).error, 'area_no_counter');
  assert.equal((await counters('PRESS', ['count.x'])).error, 'counter_unknown');
  assert.equal((await counters('PAINT', ['count.c'])).error, 'area_unknown');
  assert.equal(await send('count.c', line('M-000007', 'PRESS P-01', '09:00')), 'not_counter');
  assert.deepEqual(await counters('PRESS', ['count.b', 'count.c', 'count.c']), {});
  assert.deepEqual((await area('PRESS')).counters, ['count.b', 'count.c']);
  assert.equal(await send('count.a', line('M-000007', 'PRESS P-01', '09:01')), 'not_counter');
  assert.equal(await send('count.c', line('M-000007', 'PRESS P-01', '09:02')), 'ตรง');
  const trail = await w.db.one(`select old_value, new_value, changed_by from ams_audit where row_key = $1`, [`${NO} PRESS`]);
  assert.deepEqual(trail, { old_value: 'count.a, count.b', new_value: 'count.b, count.c', changed_by: 'acc.asset' });
});
test('whoever has counted in the area, or whose phone was there, stays on its list', async () => {
  await tell('b', 'PRESS', 2, false);
  const refused = await counters('PRESS', ['count.a']);
  assert.deepEqual([refused.error, refused.detail], ['counter_has_counted', ['คนนับ ข', 'คนนับ ค']]);
  await w.db.q(`update ams_user set active = false where user_id = 'count.b'`);
  assert.deepEqual(await counters('PRESS', ['count.b', 'count.c', 'count.a']), {}, 'somebody beside them is fine');
  await w.db.q(`update ams_user set active = true where user_id = 'count.b'`);
  await tell('b', 'PRESS', 0, false);
});

test('seen is yes or no for every item, also when somebody has found a thing without a number', async () => {
  assert.equal(await send('count.a', line(null, 'WELD W-01', '09:10', 'เครื่องเจียร')), 'นอกทะเบียน');
  const { items } = await get('count.a', '/list');
  assert.deepEqual(items.map((i: any) => i.seen), [true, false, false, false, false, false]);
});

const finish = async (who: 'a' | 'b', location: string) =>
  post(`count.${who}`, `/rounds/${NO}/areas/${location}/finish`, { phoneId: phones[who] });
test('everybody has pressed: the area ends by itself when the last photo arrives', async () => {
  await tell('a', 'WELD', 0, false);
  assert.deepEqual([(await finish('b', 'WELD')).finished, await tell('b', 'WELD', 1, true)], [false, { finished: false }]);
  assert.equal((await area('WELD')).atWork.find(p => p.name === 'คนนับ ก')!.pressed, false);
  const waits = await finish('a', 'WELD');
  assert.deepEqual([waits.finished, waits.waitingFor.length], [false, 1]);
  assert.deepEqual([waits.waitingFor[0].name, waits.waitingFor[0].waiting, waits.waitingFor[0].pressed], ['คนนับ ข', 1, true]);
  assert.deepEqual(await tell('b', 'WELD', 0, true), { finished: true });
  assert.ok((await area('WELD')).finishedAt);
  assert.equal((await counters('WELD', ['count.a', 'count.b', 'count.c'])).error, 'area_finished');
});
test('a phone that still counts is not the end, and with the last area the follow-up begins', async () => {
  await tell('a', 'PRESS', 0, false);
  assert.deepEqual([await tell('b', 'PRESS', 1, true), await tell('b', 'PRESS', 0, true)], [{ finished: false }, { finished: false }]);
  assert.equal(await send('count.c', line('M-000047', 'OFFICE', '09:30')), 'ผิดที่');
  await post('count.c', `/rounds/${NO}/areas/OFFICE/finish`);
  await finish('a', 'PRESS');
  const { status, totals } = (await get('acc.asset')) as RoundView;
  assert.deepEqual([status, totals], ['ตามของ', { 'ตรง': 1, 'ผิดที่': 1, 'หาไม่เจอ': 4, 'นอกทะเบียน': 1 }]);
});

test('no place is no place, whether the phone sends null or leaves it out', () => {
  const want = { location: 'WELD', room: 'W-01', roomMatters: true };
  assert.deepEqual([judge(want, { location: null, room: null }), judge(want, {} as any)], ['ตรง', 'ตรง']);
});
test('only a photo of the holder is evidence, and not for the holder himself', async () => {
  setNow(at('10:00'));
  const { lineId, serialNo } = await follow('office.keeper', 'M-000045');
  assert.equal(serialNo, 'NB14-2606-815', 'the number to compare with the photo');
  assert.equal((await follow('weld.keeper', 'M-000045')).serialNo, null, 'not for people of another area');
  const seen = () => send('office.keeper', line('M-000045', null, '10:00'));
  assert.ok((await attach('office.keeper', lineId, COUNT_FILE.paper)).fileId);
  assert.equal(await seen(), 'no_photo', 'his own picture as a paper');
  // the keeper holds the laptop himself
  await w.db.q(`update ams_user set employee_no = null where user_id = 'staff.061'`);
  await w.db.q(`update ams_user set employee_no = '10000061' where user_id = 'office.keeper'`);
  await attach('office.keeper', lineId, COUNT_FILE.holder);
  assert.equal(await seen(), 'own_photo');
  const files = async (who: string) => (await follow(who, 'M-000045')).files.map(f => f.mine);
  assert.deepEqual([await files('office.keeper'), await files('acc.asset')], [[true, true], [false, false]]);
  await w.db.q(`update ams_user set employee_no = null where user_id = 'office.keeper'`);
  await w.db.q(`update ams_user set employee_no = '10000061' where user_id = 'staff.061'`);
  await attach('staff.061', lineId, COUNT_FILE.holder);
  assert.equal(await seen(), 'ตรง');
});

test('a thing in the wrong place needs a move: another cost center says nothing about the place', async () => {
  const wrong = () => follow('acc.asset', 'M-000047');
  await w.db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on, approved_by, approved_on)
                values ('RQ-1', 'เปลี่ยน cost center', 'รอบัญชี', 'x', 'office.keeper', '2027-01-11', 'office.head', '2027-01-11')`);
  await w.db.q(`insert into ams_request_item (request_no, item_id) values ('RQ-1', 'M-000047')`);
  assert.deepEqual([(await wrong()).answer, (await wrong()).request], [null, null]);
  await w.db.q(`update ams_request set status = 'ยกเลิก', closed_by = 'office.keeper' where request_no = 'RQ-1'`);
  const no = await createRequest(w.db, await user('office.keeper'),
    { type: 'ย้ายที่', reason: 'ใช้ที่นี่ต่อ', itemIds: ['M-000047'], to: { location: 'OFFICE', room: null } });
  await approve(w.db, await user('office.head'), no);
  assert.equal((await wrong()).answer, `${no} อนุมัติแล้ว`);
});

test('a thing that was written off before the lock is still there: the old request is no answer', async () => {
  await w.db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on, approved_by, approved_on)
                values ('RQ-0', 'ตัดออก', 'เสร็จ', 'ขาย', 'press.keeper', '2027-01-11', 'prod.head', '2027-01-11')`);
  await w.db.q(`insert into ams_request_item (request_no, item_id) values ('RQ-0', 'M-000008')`);
  assert.equal(await send('press.keeper', line('M-000008', 'PRESS P-02', '10:30')), 'นอกทะเบียน');
  const { answer, request } = await follow('acc.asset', 'M-000008');
  assert.deepEqual([answer, request], [null, null]);
});

let withdrawn: string;
test('the keeper of the place stays the one who follows, also when the thing is written off already', async () => {
  const writeOff = async (itemId: string) => {
    const no = await createRequest(w.db, await user('office.keeper'), { type: 'ตัดออก', reason: 'หาย', itemIds: [itemId] });
    await approve(w.db, await user('office.head'), no);
    return no;
  };
  withdrawn = await writeOff('M-000101');
  const posting = { sapDocNo: '100000289', fiscalYear: 2027, effectiveOn: '2027-01-11' };
  await postRetirement(w.db, await user('acc.asset'), await writeOff('M-000102'), posting);
  assert.equal((await follow('acc.asset', 'M-000102')).who, 'ผู้ดูแลอาคารสำนักงาน');
});
test('a closed round stays as it was, whatever happens to its requests and numbers afterwards', async () => {
  const { follow: all } = (await get('acc.asset')) as RoundView;
  for (const f of all.filter(f => f.result === 'นอกทะเบียน')) await attach('acc.asset', f.lineId, COUNT_FILE.returned, PDF, 'application/pdf');
  assert.equal(await send('weld.keeper', line('M-000012', 'WELD W-01', '11:00')), 'ตรง');
  await w.db.q(`update ams_count_area set signed_by = 'prod.head', signed_at = $1`, [at('11:10')]);
  assert.deepEqual(await post('acc.asset', `/rounds/${NO}/close`), {});
  const result = async () => {
    const { status, totals, missing, follow } = (await get('acc.asset')) as RoundView;
    return { status, totals, missing, follow };
  };
  const closed = await result(), dates = await get('acc.asset', '/sap');
  assert.deepEqual([closed.status, closed.missing.open, closed.follow.length, dates.length], ['ปิดแล้ว', 0, 5, 5]);

  setNow(at('09:00', '20'));
  await cancel(w.db, await user('office.keeper'), withdrawn);
  await w.db.q(`update ams_sap_link set valid_to = '2027-01-20' where item_id = 'M-000012'`);
  assert.deepEqual(await result(), closed);
  assert.deepEqual(await get('acc.asset', '/sap'), dates);
  assert.equal((await follow('acc.asset', 'M-000101')).answer, `${withdrawn} อนุมัติแล้ว`);
});
