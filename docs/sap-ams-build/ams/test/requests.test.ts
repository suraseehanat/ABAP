import assert from 'node:assert/strict';
import { after, before, beforeEach, test } from 'node:test';
import { setNow } from '../server/clock.ts';
import { changeItem, itemRow } from '../server/items.ts';
import { routes } from '../server/routes/requests.ts';
import { world } from './world.ts';

let w: Awaited<ReturnType<typeof world>>;
type Caller = Awaited<ReturnType<typeof w.as>>;
let weld: Caller, press: Caller, office: Caller, head: Caller, officeHead: Caller;
let accounting: Caller, staff61: Caller, staff74: Caller;

before(async () => {
  w = await world(routes, '2027-02-11T09:00:00+07:00');
  // what the first reading round brings: the cost center decides who approves
  await w.db.q(
    `insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                                cost_center, plant, quantity, apc, nbv, read_at)
     select company_code, asset_no, sub_no, '01', 'plan', '2027-12-31'::date, '00002000', 'x',
            case when max(location) = 'OFFICE' then '0000001040' else '0000001010' end, '1000', count(*), 90000, 1,
            '2027-02-11T05:00:00+07:00'::timestamptz
     from ams_sap_link join ams_item using (item_id) group by 1, 2, 3`);
  await w.db.q(`select setval('ams_request_no', 14)`);
});
// back to this morning, and a login of a later day has cleared away the sessions of today
beforeEach(async () => {
  setNow('2027-02-11T09:00:00+07:00');
  const users = ['weld.keeper', 'press.keeper', 'office.keeper', 'prod.head', 'office.head',
    'acc.asset', 'staff.061', 'staff.074'];
  [weld, press, office, head, officeHead, accounting, staff61, staff74] = await Promise.all(users.map(w.as));
});
after(() => w.stop());

const move = (itemIds: string[], location: string, room: string | null = null) =>
  ({ type: 'ย้ายที่', reason: 'จัดผังใหม่', itemIds, to: { location, room } });
/** Asks and gets it approved, so that a test can start at the arrival. */
const approved = async (asker: Caller, body: object, decider = head) => {
  const asked = await asker.post('/requests', body);
  assert.equal(asked.status, 200, JSON.stringify(asked.body));
  assert.equal((await decider.post(`/requests/${asked.body.requestNo}/approve`)).status, 200);
  return asked.body.requestNo as string;
};
const messages = (no: string) =>
  w.db.q('select kind, asset_no, effective_on, payload, status from ams_outbox where request_no = $1', [no]);

test('the welding machine moves from W-01 to W-02 as in the handbook', async () => {
  const asked = (await weld.post('/requests', { ...move(['M-000012'], 'WELD', 'W-02'), plannedOn: '2027-02-15' })).body;
  assert.equal(asked.requestNo, 'RQ-2027-0015');
  assert.equal(asked.waitingFor, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
  assert.deepEqual([asked.mayApprove, asked.mayConfirm, asked.mayCancel], [false, false, true]);

  setNow('2027-02-12T10:00:00+07:00');
  const decided = (await (await w.as('prod.head')).post('/requests/RQ-2027-0015/approve')).body;
  assert.deepEqual([decided.status, decided.waitingFor], ['รออนุมัติ', 'รอยืนยันรับจากผู้ดูแลพื้นที่เชื่อม']);
  assert.equal((await itemRow(w.db, 'M-000012'))!.room, 'W-01');            // nothing moves on paper before it moves on the floor

  setNow('2027-02-15T15:05:00+07:00');
  const done = (await (await w.as('weld.keeper')).post('/requests/RQ-2027-0015/confirm', { movedOn: '2027-02-15' })).body;
  assert.deepEqual([done.status, done.waitingFor, done.movedOn], ['เสร็จ', null, '2027-02-15']);
  assert.deepEqual(done.steps.map((s: any) => `${s.title} ${s.state}`), ['ขอ done', 'อนุมัติ done', 'รับของ done', 'ส่งเข้า SAP next']);
  assert.equal(done.items[0].from.room, 'W-01');
  const m = await w.db.one(`select * from ams_move where request_no = 'RQ-2027-0015'`);
  assert.deepEqual([m!.from_plant, m!.from_location, m!.from_room, m!.to_plant, m!.to_location, m!.to_room, m!.moved_on],
    ['1000', 'WELD', 'W-01', '1000', 'WELD', 'W-02', '2027-02-15']);
  assert.deepEqual(await messages('RQ-2027-0015'), [{ kind: 'ย้ายและส่งมอบ', asset_no: '000000200012', effective_on: '2027-02-15',
    payload: { location: 'WELD', room: 'W-02' }, status: 'รอส่ง' }]);
  const trail = await w.db.q(`select field, old_value, new_value, changed_by from ams_audit where row_key = 'M-000012'`);
  assert.deepEqual(trail, [{ field: 'room', old_value: 'W-01', new_value: 'W-02', changed_by: 'weld.keeper' }]);
});

// The next three tests prove the locks (for update in server/requests.ts) only on a real PostgreSQL, see
// TEST_DATABASE_URL in README.md. PGlite has one connection: there they pass without any lock as well
test('a second confirmation changes nothing, whether pressed twice or by two people at once', async () => {
  const no = await approved(weld, move(['M-000005'], 'PRESS', 'P-01'));
  const both = await Promise.all([press.post(`/requests/${no}/confirm`), press.post(`/requests/${no}/confirm`)]);
  assert.deepEqual(both.map(a => [a.status, a.body.status]), [[200, 'เสร็จ'], [200, 'เสร็จ']]);
  assert.equal((await w.db.q('select 1 from ams_move where request_no = $1', [no])).length, 1);
  assert.equal((await messages(no)).length, 1);
});

test('confirmed and withdrawn at the same moment: only one of them happens', async () => {
  const no = await approved(weld, move(['M-000012'], 'PRESS', 'P-01'));
  const [arrived, withdrawn] = await Promise.all([press.post(`/requests/${no}/confirm`), weld.post(`/requests/${no}/cancel`)]);
  assert.deepEqual([arrived.status, withdrawn.status].sort(), [200, 409]);
  const moves = await w.db.q('select 1 from ams_move where request_no = $1', [no]);
  assert.equal(moves.length, arrived.status === 200 ? 1 : 0);
});

test('two people cannot ask for the same item at the same time', async () => {
  const ask = move(['M-000007'], 'PAINT', 'PT-01');
  const both = await Promise.all([press.post('/requests', ask), press.post('/requests', ask)]);
  assert.deepEqual(both.map(a => a.status).sort(), [200, 409]);
  const refused = both.find(a => a.status === 409)!.body;
  assert.equal(refused.error, 'request_item_busy');
  assert.equal(refused.detail.requestNo, both.find(a => a.status === 200)!.body.requestNo);
});

test('only the keeper of the item asks, only the head of its cost center approves, only the destination confirms', async () => {
  assert.equal((await office.post('/requests', move(['M-000008'], 'PRESS', 'P-01'))).body.error, 'request_item_not_yours');
  assert.equal((await staff61.post('/requests', move(['M-000045'], 'OFFICE'))).body.error, 'request_item_not_yours');
  assert.equal((await head.post('/requests', move(['M-000008'], 'PRESS', 'P-01'))).body.error, 'no_right');
  const no = (await press.post('/requests', move(['M-000008'], 'WELD', 'W-01'))).body.requestNo;
  assert.equal((await officeHead.post(`/requests/${no}/approve`)).body.error, 'request_not_your_department');
  assert.equal((await weld.post(`/requests/${no}/approve`)).body.error, 'no_right');
  assert.equal((await weld.post(`/requests/${no}/confirm`)).body.error, 'request_not_approved');
  await head.post(`/requests/${no}/approve`);
  assert.equal((await press.post(`/requests/${no}/confirm`)).body.error, 'request_not_your_area');
  assert.equal((await office.get(`/requests/${no}`)).status, 404);
  assert.equal((await weld.get(`/requests/${no}`)).body.items[0].from.room, 'P-02');     // the receiver sees where it comes from
  assert.equal((await press.post(`/requests/${no}/cancel`)).body.status, 'ยกเลิก');
  assert.equal((await weld.post(`/requests/${no}/confirm`)).body.error, 'request_changed');
});

test('a person with two roles does not approve the own request', async () => {
  await w.db.q(`insert into ams_user_role
                values ('press.keeper', 'หัวหน้าแผนก', '1000', null, null, '0000001010', '2027-01-11', '2027-02-11')`);
  const asked = (await press.post('/requests', move(['M-000009'], 'PRESS', 'P-01'))).body;
  assert.equal(asked.mayApprove, false);
  assert.equal(asked.waitingFor, 'รออนุมัติจากหัวหน้าฝ่ายผลิต');
  assert.equal((await press.post(`/requests/${asked.requestNo}/approve`)).body.error, 'request_own');
  const refused = await head.post(`/requests/${asked.requestNo}/reject`, { reason: 'ห้องนี้เต็มแล้ว' });
  assert.equal(refused.body.status, 'ไม่อนุมัติ');
  const { at, ...last } = refused.body.steps.at(-1);
  assert.deepEqual(last, { title: 'ไม่อนุมัติ', who: 'หัวหน้าฝ่ายผลิต', state: 'stopped', note: 'ห้องนี้เต็มแล้ว' });
  assert.equal((await head.post(`/requests/${asked.requestNo}/approve`)).body.error, 'request_changed');
  await w.db.q(`delete from ams_user_role where user_id = 'press.keeper' and role = 'หัวหน้าแผนก'`);
});

test('another plant is refused, and so is a place that does not exist or changes nothing', async () => {
  const ask = async (to: object) => (await press.post('/requests', { ...move(['M-000031'], 'PRESS'), to })).body.error;
  assert.equal(await ask({ plant: '1100', location: 'WH01' }), 'request_other_plant');
  assert.equal(await ask({ location: 'PRESS', room: 'W-01' }), 'request_place_unknown');
  assert.equal(await ask({ location: 'PRESS' }), 'request_nothing_changes');
  assert.equal(await ask({}), 'request_no_destination');
  assert.equal((await press.post('/requests', { ...move(['M-000031'], 'WELD'), reason: ' ' })).body.error, 'request_reason');
  const noSuchDay = { ...move(['M-000031'], 'WELD'), plannedOn: '2027-02-30' };
  assert.equal((await press.post('/requests', noSuchDay)).body.error, 'request_bad_day');
  assert.equal((await press.post('/requests', move([], 'WELD'))).body.error, 'request_incomplete');
  assert.equal((await press.post('/requests', move(['M-999999'], 'WELD'))).body.error, 'item_not_found');
});

test('a request without a word about the room is refused, no room at all has to be said on purpose', async () => {
  const ask = async (to: object) => (await press.post('/requests', { ...move(['M-000009'], 'PRESS'), to })).body;
  assert.equal((await ask({ location: 'PRESS' })).error, 'request_room');
  assert.equal((await ask({ plant: '1100', location: 'WH01' })).error, 'request_other_plant', 'this one first, as before');
  const { requestNo: no } = await ask({ location: 'PRESS', room: null });
  assert.equal((await press.post(`/requests/${no}/cancel`)).status, 200);
});
test('nobody can approve what has no cost center in AMS yet, and the message says that this is the reason', async () => {
  // a machine accounting has not entered yet, together with one that has a number
  await w.db.q(`insert into ams_item (item_id, name, status, plant, location, room)
                values ('M-000099', 'เครื่องเจียร', 'พร้อมใช้', '1000', 'PRESS', 'P-02')`);
  const ask = async (...ids: string[]) => (await press.post('/requests', move(ids, 'PRESS', 'P-01'))).body;
  const { error, detail } = await ask('M-000009', 'M-000099');
  assert.deepEqual([error, detail], ['request_no_cost_center', { itemId: 'M-000099' }]);
  await w.db.q(`update ams_user set active = false where user_id = 'prod.head'`);
  assert.equal((await ask('M-000009')).error, 'request_no_approver', 'here the head is missing, not the cost center');
  await w.db.q(`update ams_user set active = true where user_id = 'prod.head'`);
});
test('the thing stands there already when its request is received: no second line in its history', async () => {
  const no = await approved(press, move(['M-000009'], 'PRESS', 'P-01'));
  // meanwhile somebody has decided that SAP is right (server/conflict-steps.ts)
  await changeItem(w.db, 'M-000009', { room: 'P-01' }, 'press.keeper');
  const done = (await press.post(`/requests/${no}/confirm`)).body;
  assert.deepEqual([done.status, done.items[0].room], ['เสร็จ', 'P-01']);
  assert.deepEqual(await w.db.q('select 1 from ams_move where request_no = $1', [no]), []);
  assert.deepEqual(await messages(no), []);
});

test('a laptop changes hands: the holder asks, the new holder confirms in person', async () => {
  const ask = { type: 'ส่งมอบ', reason: 'ย้ายงาน', itemIds: ['M-000045'], to: { holderNo: '10000074' } };
  assert.equal((await staff61.post('/requests', { ...ask, to: { holderNo: '10009999' } })).body.error, 'request_holder_unknown');
  const no = await approved(staff61, ask, officeHead);
  assert.equal((await staff74.get(`/requests/${no}`)).body.waitingFor, 'รอยืนยันรับจากพนักงาน 10000074');
  for (const other of [staff61, office])
    assert.equal((await other.post(`/requests/${no}/confirm`)).body.error, 'request_not_the_holder');
  assert.equal((await staff74.post(`/requests/${no}/confirm`, { movedOn: '2027-02-01' })).body.status, 'เสร็จ');
  const item = (await itemRow(w.db, 'M-000045'))!;
  assert.deepEqual([item.holder_no, item.location, item.room], ['10000074', 'OFFICE', 'B-201']);
  assert.deepEqual((await messages(no))[0].payload, { holder_no: '10000074' });      // the place is the same, so it is not sent
  // to himself in another area: that is a move, and the area there has to be asked
  const to = { location: 'PAINT', room: 'PT-01', holderNo: '10000074' };
  assert.equal((await staff74.post('/requests', { ...ask, to })).body.error, 'request_nothing_changes');
});

test('a new machine is ready for use from the day the area accepts it', async () => {
  await w.db.q(`update ams_item set status = 'ยังไม่ส่งมอบ', ready_on = null where item_id = 'M-000006'`);
  const to = { location: 'PRESS', room: 'P-01' };
  const no = await approved(press, { type: 'ส่งมอบ', reason: 'ติดตั้งเสร็จ', itemIds: ['M-000006'], to });
  assert.equal((await press.post(`/requests/${no}/confirm`, { movedOn: '2027-02-10' })).status, 200);
  const item = (await itemRow(w.db, 'M-000006'))!;
  assert.deepEqual([item.status, item.ready_on], ['พร้อมใช้', '2027-02-10']);
  assert.deepEqual(await messages(no), []);           // it stands where it stood, so SAP hears nothing
});

test('the day of the move is a real day', async () => {
  const no = await approved(press, move(['M-000006'], 'PRESS', 'P-02'));
  const confirm = async (body: object) => (await press.post(`/requests/${no}/confirm`, body)).body;
  assert.equal((await confirm({ movedOn: '2027-02-12' })).error, 'request_future_day');
  assert.equal((await confirm({ movedOn: '15.02.2027' })).error, 'request_bad_day');
  const early = await confirm({ movedOn: '2027-02-09' });                            // accepted by the area on 10.02.2027
  assert.equal(early.error, 'request_before_last_move');
  assert.equal(early.detail.lastMove, '2027-02-10');

  // the keeper insists: a line of history, the item stays, SAP gets nothing, and the request says so
  const late = await confirm({ movedOn: '2027-02-09', late: true });
  assert.equal(late.status, 'เสร็จ');
  assert.match(late.steps.at(-1).note, /AS02/);
  assert.equal((await itemRow(w.db, 'M-000006'))!.room, 'P-01');
  assert.deepEqual(await messages(no), []);
  const m = await w.db.one('select from_room, to_room, moved_on from ams_move where request_no = $1', [no]);
  assert.deepEqual(m, { from_room: 'P-01', to_room: 'P-02', moved_on: '2027-02-09' });
});

test('lost items and items in a running count stay where they are', async () => {
  const ask = move(['M-000030'], 'OFFICE', 'B-201'), reason = async () => (await office.post('/requests', ask)).body.error;
  await w.db.q(`update ams_item set status = 'หาไม่เจอ' where item_id = 'M-000030'`);
  assert.equal(await reason(), 'request_item_lost');
  await w.db.q(`update ams_item set status = 'พร้อมใช้' where item_id = 'M-000030'`);
  const no = await approved(office, ask, officeHead);
  await w.db.q(`insert into ams_count_round values ('CR-2027-09', '1000', 'กำลังนับ', 'acc.asset', '2027-02-11T08:00:00+07:00')`);
  await w.db.q(`insert into ams_count_expected values ('CR-2027-09', 'M-000030', 'OFFICE', null, null, 'พร้อมใช้')`);
  assert.equal((await office.post(`/requests/${no}/confirm`)).body.error, 'request_item_counting');
  await w.db.q(`update ams_count_round set status = 'ตามของ'`);
  assert.equal((await office.post(`/requests/${no}/confirm`)).body.status, 'เสร็จ');
});

test('five lost chairs of one SAP number are retired, forty-five stay', async () => {
  const chairs = [112, 113, 127, 138, 144].map(n => `M-000${n}`);
  await w.db.q(`update ams_item set status = 'หาไม่เจอ' where item_id = any($1)`, [chairs]);
  const ask = { type: 'ตัดออก', reason: 'หาย ค้นทุกพื้นที่แล้ว', itemIds: chairs };
  assert.equal((await office.post('/requests', { ...ask, reason: 'พังแล้ว' })).body.error, 'request_cause');
  const no = await approved(office, ask, officeHead);
  assert.equal((await itemRow(w.db, chairs[0]))!.status, 'รอตัดออก');
  const seen = (await accounting.get(`/requests/${no}`)).body;
  assert.deepEqual([seen.status, seen.waitingFor, seen.mayPost], ['รอบัญชี', 'รอเลขเอกสาร SAP จากบัญชีสินทรัพย์', true]);
  assert.deepEqual(seen.numbers, [{ assetNo: '000000500003', subNo: '0000', items: 5, quantity: '50.000', apc: '90000.00' }]);

  const post = async (body: object) => (await accounting.post(`/requests/${no}/post`, { fiscalYear: 2027, ...body })).body;
  assert.equal((await office.post(`/requests/${no}/post`)).body.error, 'no_right');
  assert.equal((await post({ effectiveOn: '2027-02-11' })).error, 'request_document');
  assert.equal((await post({ sapDocNo: '100000289', effectiveOn: '2025-12-31' })).error, 'request_document');
  const early = { sapDocNo: '100000289', fiscalYear: 2025, effectiveOn: '2025-12-31' };
  assert.equal((await post(early)).error, 'request_before_sap_number');
  const done = await post({ sapDocNo: '100000289', effectiveOn: '2027-02-11' });
  assert.deepEqual([done.status, done.posting], ['เสร็จ', { sapDocNo: '0100000289', effectiveOn: '2027-02-11' }]);
  assert.deepEqual([done.steps.at(-1).title, done.steps.at(-1).at], ['ลงบัญชี', '2027-02-11']);
  assert.equal((await post({ sapDocNo: '100000289', effectiveOn: '2027-02-11' })).status, 'เสร็จ');     // the answer was lost
  assert.equal((await itemRow(w.db, chairs[4]))!.status, 'ตัดออกแล้ว');
  const open = await w.db.q(`select 1 from ams_sap_link where asset_no = '000000500003' and valid_to is null`);
  assert.equal(open.length, 45);
  const tag = await w.db.one(`select closed_on, closed_reason from ams_tag where tag_no = 'TC-FN-0112'`);
  assert.deepEqual(tag, { closed_on: '2027-02-11', closed_reason: `ตัดออก ${no}` });
});

test('a sale that falls through gives the item its old status back', async () => {
  await w.db.q(`update ams_item set status = 'ส่งซ่อม' where item_id = 'M-000005'`);
  const no = await approved(press, { type: 'ตัดออก', reason: 'ขาย', itemIds: ['M-000005'] });
  assert.equal((await press.post('/requests', move(['M-000005'], 'PRESS', 'P-02'))).body.error, 'request_item_busy');
  assert.equal((await press.post(`/requests/${no}/cancel`)).body.status, 'ยกเลิก');
  assert.equal((await itemRow(w.db, 'M-000005'))!.status, 'ส่งซ่อม');
  const posting = { sapDocNo: '1', fiscalYear: 2027, effectiveOn: '2027-02-11' };
  assert.equal((await accounting.post(`/requests/${no}/post`, posting)).body.error, 'request_changed');
});

test('everybody gets the list of what waits for them', async () => {
  const nos = async (who: Caller, box: string) => (await who.get(`/requests?box=${box}`)).body.map((r: any) => r.requestNo);
  const ask = { type: 'ส่งมอบ', reason: 'คนใหม่', itemIds: ['M-000041'], to: { holderNo: '10000061' } };
  const no = (await office.post('/requests', ask)).body.requestNo;
  assert.ok((await nos(office, 'mine')).includes(no));
  assert.deepEqual(await nos(officeHead, 'approve'), [no]);
  assert.ok(!(await nos(head, 'approve')).includes(no));
  assert.deepEqual(await nos(staff61, 'receive'), []);
  await officeHead.post(`/requests/${no}/approve`);
  assert.deepEqual([await nos(officeHead, 'approve'), await nos(staff61, 'receive')], [[], [no]]);
  assert.ok(!(await nos(weld, 'all')).includes(no));
  assert.ok((await nos(accounting, 'all')).includes(no));
});

test('a machine is offered together with the parts fixed to it, a stranger learns why not', async () => {
  await w.db.q(`insert into ams_item (item_id, parent_item_id, tag_no, name, status, plant, location, room)
                values ('M-000013', 'M-000012', 'TC-MC-0013', 'แขนกลหยิบชิ้นงาน', 'พร้อมใช้', '1000', 'WELD', 'W-02')`);
  const find = async (who: Caller, q: string) => (await who.get('/request-items?q=' + encodeURIComponent(q))).body;
  assert.deepEqual((await find(weld, 'TC-MC-0012')).map((f: any) => f.item.itemId), ['M-000012', 'M-000013']);
  assert.deepEqual((await find(weld, 'แขนกล')).map((f: any) => f.obstacles), [{}]);
  assert.deepEqual(await find(office, 'แขนกล'), []);
  assert.equal((await find(office, 'TC-MC-0013'))[0].obstacles['ย้ายที่'], 'request_item_not_yours');
  assert.equal((await head.get('/request-items?q=x')).body.error, 'no_right');
  const nowhere = { plant: '1000', location: 'OFFICE', room: null, holderNo: null };
  const [held] = await find(staff61, 'TC-IT-0015'), [busy] = await find(staff74, 'TC-IT-0011');
  assert.deepEqual([held.at, busy.at, busy.openRequest], [nowhere, nowhere, null], 'who holds it and what is asked for it is not his business');
  const people = (await weld.get('/people?q=074')).body;
  assert.deepEqual(people, [{ employeeNo: '10000074', name: 'พนักงาน 10000074' }]);
});
