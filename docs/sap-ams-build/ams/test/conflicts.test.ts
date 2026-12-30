// AMS and SAP disagree: when a conflict opens and when not,
// who looks, who decides, and what follows from the decision.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { loadUser } from '../server/auth.ts';
import { setNow } from '../server/clock.ts';
import { whatNext } from '../server/conflicts.ts';
import { sendRound } from '../server/jobs/sender.ts';
import { readAll, readOne } from '../server/jobs/sync.ts';
import { approve, confirm, createRequest } from '../server/requests.ts';
import { routes } from '../server/routes/conflicts.ts';
import { agree, same } from '../shared/sap.ts';
import type { ConflictCase, NewRequest } from '../shared/types.ts';
import { assetKey, itemId } from '../story/seed.ts';
import { world } from './world.ts';

let sapProcess: ChildProcess, w: Awaited<ReturnType<typeof world>>;
const sim = async (what: string, body: object = {}): Promise<any> => {
  const r = await fetch(`${process.env.SAP_URL}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) });
  const answer = await r.json();
  assert.equal(r.status, 200, JSON.stringify(answer));
  return answer;
};
before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'],
    { cwd: join(import.meta.dirname, '..'), env: { ...process.env, SAP_PORT: '0', SAP_DAY: '2027-02-11' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  process.env.SAP_URL = `http://127.0.0.1:${port}`;
  w = await world(routes, '2027-02-11T05:00:00+07:00');
  await w.db.q('update ams_company set last_closed_year = 2026');
  assert.equal((await readAll(w.db)).error, null);
});
after(async () => { sapProcess.removeAllListeners('exit'); sapProcess.kill(); await w.stop(); });

const at = (moment: string) => setNow(`${moment}:00+07:00`);
/** The daily reading of a morning. Both calendars go on together. */
async function morning(date: string) {
  await sim('day', { date }); at(`${date}T05:00`);
  assert.equal((await readAll(w.db)).error, null);
}
/** A move as people do it: asked for, approved, received. */
async function move(n: number, on: string, to: NewRequest['to'], users: string[], type: NewRequest['type'] = 'ย้ายที่') {
  const [asks, approves, receives] = await Promise.all(users.map(async u => (await loadUser(w.db, u))!));
  at(`${on}T10:00`);
  const no = await createRequest(w.db, asks, { type, reason: 'จัดผังใหม่', itemIds: [itemId(n)], to });
  await approve(w.db, approves, no);
  await confirm(w.db, receives, no, on);
}
/** An accountant types over a field in AS02, from a day on. */
const typedOver = (asset: string, from: string, fields: object) => sim('change', { asset, from, fields });
const rowsOf = (n: number) => w.db.q('select * from ams_conflict where item_id = $1 order by conflict_id', [itemId(n)]);
const short = async (n: number) => (await rowsOf(n)).map(c => [c.field, c.ams_value, c.sap_value, c.status, c.decision]);
const messages = (asset: string) =>
  w.db.q('select * from ams_outbox where asset_no = $1 order by message_id', [assetKey(asset).assetNo]);
const item = (n: number) => w.db.one('select * from ams_item where item_id = $1', [itemId(n)]) as Promise<Record<string, any>>;
const intervals = async (asset: string) => ((await sim('state', { asset })).anlz as any[])
  .map(r => [r.adatu, r.stort.trim(), r.raumn.trim(), r.pernr]).sort();
/** What a user sees about an item, and what happens when he presses. */
function as(user: string, n: number) {
  const press = async (step: string, body: object) => {
    const r = await (await w.as(user)).post(`/conflicts/${(await rowsOf(n)).at(-1)!.conflict_id}/${step}`, body);
    return r.body.error ?? r.status;
  };
  return {
    cases: async () => ((await (await w.as(user)).get('/conflicts')).body as ConflictCase[]).filter(c => c.itemId === itemId(n)),
    see: (body: object) => press('see', body), decide: (side: 'AMS' | 'SAP') => press('decide', { decision: `${side} ถูก` }),
  };
}

test('01.03 to 03.03.2027: typed over in SAP, seen in W-02, sent again, closed by the next morning', async () => {
  await move(12, '2027-02-15', { plant: '1000', location: 'WELD', room: 'W-02' }, ['weld.keeper', 'prod.head', 'weld.keeper']);
  assert.equal((await sendRound(w.db)).sent, 1);
  await morning('2027-03-01');
  assert.deepEqual(await rowsOf(12), []);
  at('2027-03-01T14:10');
  await typedOver('200012-0', '2027-02-15', { room: 'W-01' });

  await morning('2027-03-02');
  assert.deepEqual(await short(12), [['room', 'W-02', 'W-01', 'รอดูของ', null]]);
  assert.equal((await item(12)).room, 'W-02', 'AMS keeps its value');
  at('2027-03-02T09:20');
  const keeper = as('weld.keeper', 12), [c] = await keeper.cases();
  assert.deepEqual([c.about, c.ams, c.amsSince, c.requestNo, c.sap, c.sapBefore, c.foundAt, c.mine],
    ['ที่ตั้ง', 'WELD / W-02', '2027-02-15', 'RQ-2027-0001', 'WELD / W-01', 'W-02', '2027-03-01T22:00:00.000Z', true]);
  assert.equal(await keeper.decide('AMS'), 'conflict_look_first');
  assert.equal(await keeper.see({ tag: 'TC-MC-0012' }), 'conflict_place');
  assert.equal(await keeper.see({ place: 'AMS', tag: 'TC-MC-0005' }), 'conflict_other_item');
  assert.equal(await keeper.see({ place: 'AMS', tag: 'https://tag.example.com/TC-MC-0012' }), 200);
  assert.equal(await keeper.decide('SAP'), 'conflict_not_seen');

  at('2027-03-02T09:30');
  assert.equal(await keeper.decide('AMS'), 200);
  assert.equal(await keeper.decide('AMS'), 200, 'pressed twice');
  assert.equal(await keeper.decide('SAP'), 'conflict_decided');
  const [, again, more] = await messages('200012-0');
  assert.equal(more, undefined);
  assert.deepEqual([again.effective_on, again.payload, again.conflict_id],
    ['2027-02-15', { room: 'W-02', location: 'WELD' }, c.conflictId]);
  at('2027-03-02T09:45');
  assert.equal((await sendRound(w.db)).sent, 1);
  assert.deepEqual((await intervals('200012-0')).map(i => [i[0], i[2]]),
    [['19000101', 'W-01'], ['20270215', 'W-02']], 'no third interval');
  const [waiting] = await keeper.cases();
  assert.deepEqual([waiting.status, waiting.sending, waiting.equal], ['รอตัดสิน', 'ส่งแล้ว', true]);

  await morning('2027-03-03');
  assert.deepEqual(await short(12), [['room', 'W-02', 'W-01', 'ปิดแล้ว', 'AMS ถูก']]);
  const [closed] = await keeper.cases();
  assert.deepEqual([closed.status, closed.decidedBy, closed.seen!.value],
    ['ปิดแล้ว', 'ผู้ดูแลพื้นที่เชื่อม', 'W-02'], 'people see how it ended');
});

test('who sees it and who may decide', async () => {
  await typedOver('200005-0', '2027-03-03', { room: 'W-02' });
  await morning('2027-03-04');
  at('2027-03-04T09:00');
  const sees = {
    'weld.keeper': 'mine', 'prod.head': 'sees', 'acc.asset': 'sees', auditor: 'sees', 'press.keeper': '-', 'office.head': '-',
  };
  for (const [user, what] of Object.entries(sees)) {
    const [c] = await as(user, 5).cases();
    assert.equal(!c ? '-' : c.mine ? 'mine' : 'sees', what, user);
  }
  assert.equal(await as('press.keeper', 5).see({ place: 'AMS', tag: 'TC-MC-0005' }), 'conflict_not_yours');
  assert.equal(await as('acc.asset', 5).decide('AMS'), 'no_right');
  assert.equal(await as('prod.head', 5).decide('AMS'), 'conflict_not_yours', 'he answers for people, not for places');
});

test('SAP is right: the item takes the place of SAP, with a move and an audit trail, and nothing is sent', async () => {
  at('2027-03-04T09:20');
  const keeper = as('weld.keeper', 5), before = (await messages('200005-0')).length;
  await keeper.see({ place: 'SAP', tag: 'TC-MC-0005' });
  assert.equal((await keeper.cases())[0].fits, 'SAP');
  assert.equal(await keeper.decide('SAP'), 200);
  assert.equal((await item(5)).room, 'W-02');
  const moved = await w.db.one('select * from ams_move where item_id = $1 order by move_id desc limit 1', [itemId(5)]);
  assert.deepEqual([moved!.from_room, moved!.to_room, moved!.moved_on], ['W-01', 'W-02', '2027-03-03'], 'the day comes from SAP');
  const trail = await w.db.q(`select field, new_value, changed_by from ams_audit where row_key = $1`, [itemId(5)]);
  assert.deepEqual(trail, [{ field: 'room', new_value: 'W-02', changed_by: 'weld.keeper' }]);
  assert.equal((await messages('200005-0')).length, before);
  await morning('2027-03-05');
  assert.deepEqual(await short(5), [['room', 'W-01', 'W-02', 'ปิดแล้ว', 'SAP ถูก']]);
});

test('a new wrong interval is corrected from its own first day, not from the day of the move', async () => {
  await typedOver('200012-0', '2027-03-05', { room: 'W-01' });
  await morning('2027-03-22');
  at('2027-03-22T09:00');
  const keeper = as('weld.keeper', 12);
  await keeper.see({ place: 'AMS', tag: 'TC-MC-0012' });
  assert.equal(await keeper.decide('AMS'), 200);
  assert.equal((await messages('200012-0')).at(-1)!.effective_on, '2027-03-05');
  await sendRound(w.db);
  assert.deepEqual((await intervals('200012-0')).map(i => [i[0], i[2]]),
    [['19000101', 'W-01'], ['20270215', 'W-02'], ['20270305', 'W-02']]);
});

test('both sides changed: the message stops, its other fields wait along, one decision sends them all', async () => {
  await move(45, '2027-03-23', { holderNo: '10000074' }, ['office.keeper', 'office.head', 'staff.074'], 'ส่งมอบ');
  await w.db.q(`update ams_outbox set payload = payload || '{"location": "OFFICE", "room": null}'
                where asset_no = $1 and status = 'รอส่ง'`, [assetKey('320015-0').assetNo]);
  await w.db.q('update ams_item set room = null where item_id = $1', [itemId(45)]);          // it also left its room
  await typedOver('320015-0', '2027-03-23', { room: 'B-202' });
  await morning('2027-03-24');
  assert.deepEqual(await short(45), [['room', null, 'B-202', 'รอดูของ', null]], 'only the field somebody has changed');
  const [stopped] = await messages('320015-0');
  assert.deepEqual([stopped.status, stopped.conflict_id], ['ยกเลิก', (await rowsOf(45))[0].conflict_id]);
  await morning('2027-03-25');
  assert.equal((await rowsOf(45)).length, 1, 'the holder differs as well, but it waits for this result');

  at('2027-03-25T09:00');
  const keeper = as('office.keeper', 45);
  await keeper.see({ place: 'AMS', tag: 'TC-IT-0015' });
  assert.equal(await keeper.decide('AMS'), 200);
  assert.deepEqual((await messages('320015-0')).at(-1)!.payload, { location: 'OFFICE', room: null, holder_no: '10000074' });
  await sendRound(w.db);
  assert.deepEqual((await intervals('320015-0')).at(-1), ['20270323', 'OFFICE', '', '10000074']);
  await morning('2027-03-26');
  assert.equal((await short(45))[0][3], 'ปิดแล้ว');
});

test('a message on its way or refused is no conflict; when it was cancelled somebody has to look', async () => {
  await move(9, '2027-03-26', { plant: '1000', location: 'PRESS', room: 'P-01' }, ['press.keeper', 'prod.head', 'press.keeper']);
  await morning('2027-03-27');
  assert.deepEqual(await rowsOf(9), [], 'waiting');
  await w.db.q(`update ams_outbox set status = 'SAP ไม่รับ', tries = 1 where asset_no = $1`, [assetKey('200009-0').assetNo]);
  await morning('2027-03-28');
  assert.deepEqual(await rowsOf(9), [], 'refused: the cause has to be repaired, not the place');
  await w.db.q(`update ams_outbox set status = 'ยกเลิก' where asset_no = $1`, [assetKey('200009-0').assetNo]);
  await morning('2027-03-29');
  assert.deepEqual(await short(9), [['room', 'P-01', 'P-02', 'รอดูของ', null]]);
  await typedOver('200009-0', '2027-03-26', { room: 'P-01' });
  await morning('2027-03-30');
  assert.deepEqual(await short(9), [['room', 'P-01', 'P-02', 'ปิดแล้ว', null]], 'corrected in SAP: no decision');
});

test('typed over a second time on the day of the decision: the next morning asks again', async () => {
  await typedOver('200008-0', '2027-03-30', { room: 'P-01' });
  await morning('2027-03-31');
  at('2027-03-31T09:00');
  const keeper = as('press.keeper', 8);
  await keeper.see({ place: 'AMS', tag: 'TC-MC-0008' }); await keeper.decide('AMS'); await sendRound(w.db);
  await typedOver('200008-0', '2027-03-30', { room: 'P-01' });
  await morning('2027-04-01');
  assert.deepEqual(await short(8), [['room', 'P-02', 'P-01', 'ปิดแล้ว', 'AMS ถูก'], ['room', 'P-02', 'P-01', 'รอดูของ', null]]);
  const open = (await keeper.cases()).filter(c => c.status !== 'ปิดแล้ว');
  assert.deepEqual([open.length, open[0].decision], [1, null]);
});

test('location and room are one question with one scan', async () => {
  await typedOver('200006-0', '2027-04-01', { location: 'WELD', room: 'W-01' });
  await morning('2027-04-02');
  assert.deepEqual((await short(6)).map(c => c.slice(0, 3)), [['location', 'PRESS', 'WELD'], ['room', 'P-01', 'W-01']]);
  at('2027-04-02T09:00');
  const cases = await as('press.keeper', 6).cases();
  assert.deepEqual(cases.map(c => [c.about, c.ams, c.sap, c.sapBefore]),
    [['ที่ตั้ง', 'PRESS / P-01', 'WELD / W-01', 'PRESS / P-01']]);
  const there = as('weld.keeper', 6);            // the keeper of the area SAP names has the machine in front of him
  assert.equal(await there.see({ place: 'SAP', tag: 'TC-MC-0006' }), 200);
  assert.equal(await there.decide('SAP'), 200);
  assert.deepEqual([(await item(6)).location, (await item(6)).room], ['WELD', 'W-01']);
  assert.deepEqual((await rowsOf(6)).map(c => c.decision), ['SAP ถูก', 'SAP ถูก']);
});

test('who holds it: the head decides from the paper, nobody has to scan', async () => {
  await typedOver('320015-0', '2027-04-02', { holder_no: '10000061' });
  await morning('2027-04-03');
  at('2027-04-03T09:00');
  const head = as('office.head', 45), [c] = (await head.cases()).filter(x => x.about === 'ผู้ถือครอง');
  assert.deepEqual([c.status, c.ams, c.amsSince, c.sap, c.mine], ['รอตัดสิน', '10000074', '2027-03-23', '10000061', true]);
  assert.equal(await as('office.keeper', 45).decide('SAP'), 'conflict_not_yours');
  assert.equal(await head.decide('SAP'), 200);
  assert.equal((await item(45)).holder_no, '10000061');
});

test('label and serial number: a photo or a typed number decides, and an empty field in SAP is filled once', async () => {
  await typedOver('320011-0', '2027-04-03', { tag_no: 'TC-IT-0999' });
  await w.db.q(`update ams_item set serial_no = 'CAR-0042' where item_id = $1`, [itemId(30)]);        // SAP has none for this car
  await w.db.q(`update ams_item set serial_no = $2 where item_id = $1`, [itemId(7), 'HP60-2503-007-MORE-THAN-18']);
  await morning('2027-04-04');
  assert.deepEqual([await rowsOf(30), await rowsOf(7)], [[], []]);
  const [serial] = await messages('310004-0');
  assert.deepEqual([serial.kind, serial.payload, serial.status],
    ['เลขป้ายและ serial number', { serial_no: 'CAR-0042' }, 'รอส่ง']);
  await w.db.q(`update ams_outbox set status = 'ยกเลิก' where message_id = $1`, [serial.message_id]);
  await morning('2027-04-05');
  assert.equal((await messages('310004-0')).length, 1);
  assert.deepEqual(await short(30), [['serial_no', 'CAR-0042', null, 'รอดูของ', null]], 'it was cancelled: a person decides');

  assert.deepEqual(await short(41), [['tag_no', 'TC-IT-0011', 'TC-IT-0999', 'รอดูของ', null]]);
  at('2027-04-05T09:00');
  const laptop = as('office.keeper', 41), car = as('office.keeper', 30);
  assert.equal(await laptop.see({ tag: 'TC-IT-0999' }), 200);
  assert.equal(await laptop.decide('SAP'), 'conflict_not_in_ams', 'AMS never gave out this number');
  assert.equal(await laptop.see({ tag: 'TC-IT-0011' }), 200, 'seen again');
  assert.equal(await laptop.decide('AMS'), 200);
  assert.deepEqual((await messages('320011-0')).at(-1)!.payload, { tag_no: 'TC-IT-0011' });
  assert.equal(await car.see({ serialNo: ' ' }), 'item_bad_value');
  assert.equal(await car.see({ serialNo: 'car-0042' }), 200);
  assert.equal(await car.decide('AMS'), 200);
});

test('fifty chairs, a request that waits for accounting, a retired machine: nothing to compare', async () => {
  await typedOver('500003-0', '2027-04-05', { room: 'B-202', tag_no: 'TC-FN-0101' });
  await typedOver('200007-0', '2027-04-05', { room: 'P-02' });
  await w.db.q(`insert into ams_request (request_no, type, status, reason, requested_by, requested_on)
                values ('RQ-X', 'เปลี่ยน cost center', 'รอบัญชี', 'x', 'prod.head', '2027-04-05')`);
  await w.db.q(`insert into ams_request_item values ('RQ-X', $1, null)`, [itemId(7)]);
  await typedOver('200015-0', '2027-04-05', { room: 'B-202' });                       // retired in SAP since January
  await morning('2027-04-06');
  for (const n of [101, 7, 47]) assert.deepEqual(await rowsOf(n), [], itemId(n));
  await w.db.q(`update ams_request set status = 'เสร็จ' where request_no = 'RQ-X'`);
  at('2027-04-06T10:00');
  await readOne(w.db, assetKey('200007-0'));          // somebody presses อ่านใหม่ on the page of the item
  assert.deepEqual(await short(7), [['room', 'P-01', 'P-02', 'รอดูของ', null]], 'a single reading opens one as well');
});

test('SAP does not answer while somebody decides: what was seen stays, the decision has to be made again', async () => {
  const keeper = as('press.keeper', 7);
  await keeper.see({ place: 'AMS', tag: 'TC-MC-0007' });
  await sim('down', { on: true });
  assert.equal(await keeper.decide('AMS'), 'sap_unreachable');
  await sim('down', { on: false });
  assert.deepEqual([(await rowsOf(7))[0].decision, (await keeper.cases())[0].fits], [null, 'AMS']);
  assert.equal(await keeper.decide('AMS'), 200);
});

test('moved on after somebody has looked: he has to look again, and then SAP ถูก stops the message about the move', async () => {
  await typedOver('200012-0', '2027-04-07', { room: 'W-01' });
  await morning('2027-04-08');
  at('2027-04-08T09:00');
  const keeper = as('weld.keeper', 12), open = async () => (await keeper.cases()).find(c => c.status !== 'ปิดแล้ว')!;
  await keeper.see({ place: 'SAP', tag: 'TC-MC-0012' });
  assert.equal((await open()).fits, 'SAP');
  await move(12, '2027-04-08', { plant: '1000', location: 'PRESS', room: 'P-01' }, ['weld.keeper', 'prod.head', 'press.keeper']);
  assert.deepEqual([(await open()).status, (await open()).fits], ['รอดูของ', null]);
  assert.equal(await keeper.decide('SAP'), 'conflict_look_first');

  await keeper.see({ place: 'SAP', tag: 'TC-MC-0012' });       // nobody has really moved it
  assert.equal(await keeper.decide('SAP'), 200);
  assert.deepEqual([(await item(12)).location, (await item(12)).room], ['WELD', 'W-01']);
  assert.equal((await messages('200012-0')).at(-1)!.status, 'ยกเลิก', 'or SAP would hear PRESS / P-01');
});
test('one rule for what is the same, for the daily run and for the pages', () => {
  assert.equal(agree('room', '101', '0101'), false, 'two different rooms for SAP, so somebody has to decide');
  assert.equal(agree('room', null, ''), true);
  assert.equal(agree('serial_no', 'sw35-0815', 'SW35-0815'), true);
  assert.equal(agree('serial_no', '000815', '815'), true);
  assert.equal(agree('serial_no', 'HP60-2503-007-MORE-THAN-18', null), true, 'it stays in AMS on purpose');
  assert.equal(same('serial_no', 'HP60-2503-007-MORE-THAN-18', null), false);
});

test('the four lines of the handbook, and what the copy cannot know', () => {
  const none = { just_changed: false, asked: false, waiting: null, tried_later: null, stopped: null, messages: [] };
  const say = (sap: string | null, facts: object, field = 'room') => whatNext({ field, sap, ...none, ...facts });
  const message = (value: string | null, sent = false, tried = true) => ({ value, sent, tried });
  const changed = { just_changed: true, waiting: true }, sent = message('W-02', true), lost = message('W-02');
  assert.equal(say('W-01', { waiting: true, messages: [message('W-02')] }), 'nothing', 'the change of AMS is on its way');
  assert.equal(say('W-01', {}), 'ask', 'nothing is on its way');
  assert.equal(say('W-01', { just_changed: true, messages: [sent] }), 'ask', 'somebody has changed it in SAP');
  assert.equal(say('W-01', { ...changed, messages: [message('P-02', false, false), sent] }), 'ask', 'both sides changed');
  assert.equal(say('W-01', { asked: true }), 'nothing', 'the question is open already');
  assert.equal(say('W-02', { ...changed, messages: [message('P-02'), sent] }), 'nothing', 'our own message changed SAP');
  assert.equal(say('W-02', { ...changed, messages: [message('P-02'), lost] }), 'nothing', 'also when its answer was lost');
  assert.equal(say('W-01', { ...changed, messages: [message('P-02'), sent, message('W-01', true)] }), 'ask',
    'AMS sent W-01 once, but long ago');
  assert.equal(say(null, { ...changed, messages: [message('W-02', false, false)] }), 'ask', 'emptied, and nothing was sent');
  assert.equal(say('W-01', { tried_later: true, messages: [sent] }), 'nothing', 'the answer of SAP is older than the message');
  assert.equal(say(null, {}, 'serial_no'), 'send');
  assert.equal(say(null, { just_changed: true }, 'serial_no'), 'ask', 'somebody has deleted it');
});
