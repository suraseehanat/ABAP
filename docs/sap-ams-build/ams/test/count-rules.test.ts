// The hard cases of a count, one after the other in one round: who may look a second time, lines
// that take the place of others, phones nobody has heard from, and what each role sees of it.
import assert from 'node:assert/strict';
import { randomUUID } from 'node:crypto';
import { after, before, test } from 'node:test';
import { setNow } from '../server/clock.ts';
import { routes } from '../server/routes/count.ts';
import { COUNT_FILE, type CountAnswer, type CountFollow, type CountScan, type CountThing, type RoundView } from '../shared/types.ts';
import { addItem } from '../story/seed.ts';
import { PHOTO, world } from './world.ts';

const NO = 'CR-2027-01', at = (time: string, day = '11') => `2027-01-${day}T${time}:00+07:00`;
let w: Awaited<ReturnType<typeof world>>;
before(async () => {
  w = await world(routes, at('08:30'));
  await w.db.q(`update ams_item set status = 'ตัดออกแล้ว' where item_id > 'M-000102'`);           // two chairs are enough
  await w.db.q(`insert into ams_tag values ('TC-VH-0099', 'x', 'acc.asset', $1, null, null)`, [at('08:00')]);
  await w.db.tx(t => addItem(t, {
    n: 15, tag: 'TC-VH-0099', name: 'รถลากพาเลท', category: 'รถ', serial: null, plant: '1100', location: 'WH01', room: null,
    received: '2027-01-11',
  }));
  await post('acc.asset', '', { plant: '1000', areas: [
    { location: 'WELD', counters: ['count.a', 'count.b'] }, { location: 'PRESS', counters: ['count.a', 'count.b'] },
    { location: 'OFFICE', counters: ['count.b', 'count.c'] },
  ] });
  await post('acc.asset', `/${NO}/start`);
});
after(() => w.stop());

const post = async (user: string, path: string, body: object = {}) => (await w.as(user)).post(`/rounds${path}`, body);
const get = async (user: string, path = '') => (await (await w.as(user)).get(`/rounds/${NO}${path}`)).body;
type Line = Partial<CountScan> & { tagNo?: string | null };
const line = (tagNo: string | null, place: string, time: string, more: Line = {}): CountScan => {
  const [location, room = null] = place.split(' ');
  return {
    lineId: randomUUID(), roundNo: NO, itemId: null, tagNo, location, room, condition: 'ใช้งานอยู่', method: 'สแกน',
    countedAt: at(time), ...more,
  };
};
/** Sends lines, the clock of the server stands at the time of the last one. */
async function send(user: string, ...lines: CountScan[]): Promise<CountAnswer[]> {
  const last = lines.at(-1)?.countedAt;
  if (last) setNow(last);
  const { status, body } = await post(user, `/${NO}/lines`, { lines });
  assert.equal(status, 200, JSON.stringify(body));
  return body;
}
const one = async (user: string, l: CountScan) => { const [a] = await send(user, l); return a.refused ?? a.result; };
const finish = async (user: string, location: string, phoneId?: string) =>
  (await post(user, `/${NO}/areas/${location}/finish`, { phoneId })).body;
const totals = async () => ((await get('acc.asset')) as RoundView).totals;
const follow = async (user: string, tagNo: string) =>
  ((await get(user)) as RoundView).follow.find(f => f.tagNo === tagNo) as CountFollow;

const photo = async (user: string, l: CountScan, kind: string) =>
  (await (await w.as(user)).post(`/lines/${l.lineId}/files?kind=${encodeURIComponent(kind)}`, PHOTO, 'image/jpeg')).status;

test('one bad line does not hold back the others, whatever is wrong with it', async () => {
  const good = line('TC-MC-0005', 'WELD W-01', '09:00');
  const answers = await send('count.a', null as any, line(null, 'WELD W-01', '09:00', { method: 'รูป', note: 'a\0b' }), good);
  assert.deepEqual(answers.map(a => a.refused ?? a.result), ['line_bad', 'line_bad', 'ตรง']);
  // an error of the database: this number is too long for the column
  await w.db.q(`alter table ams_count_line add constraint test check (note <> 'broken')`);
  const [broken, next] = await send('count.a', line(null, 'WELD W-01', '09:00', { method: 'รูป', note: 'broken' }),
    line('TC-MC-0005', 'WELD W-01', '09:00'));
  assert.deepEqual([broken.refused, next.result], ['server', 'ตรง']);
  await w.db.q('alter table ams_count_line drop constraint test');
});
test('a scan needs the label of this very item and a room that exists', async () => {
  const wrong = (more: Line) => one('count.a', line('TC-MC-0005', 'WELD W-01', '09:01', more));
  assert.equal(await wrong({ itemId: 'M-000005', tagNo: null }), 'line_bad');
  assert.equal(await wrong({ itemId: 'M-000005', tagNo: 'TC-MC-0012' }), 'line_bad');
  assert.equal(await wrong({ room: '<b>x</b>' }), 'line_bad');
  assert.equal(await wrong({ itemId: 'M-000005' }), 'ตรง');
});

test('the end of an area names the counters nobody has heard from', async () => {
  const phone = randomUUID();
  await post('count.a', `/${NO}/phone`, { phoneId: phone, location: 'WELD', waiting: 0, done: false });
  await send('count.a', line('TC-MC-0012', 'WELD W-01', '09:30'));
  assert.equal(await one('count.b', line('TC-MC-0012', 'WELD W-01', '09:40')), 'ตรง', 'both have seen the welding machine');
  setNow(at('10:00'));
  assert.deepEqual(await finish('count.a', 'WELD', phone), { finished: true, waitingFor: [], unheard: ['คนนับ ข'] });
});
test('who has counted before the end does not count again, also when a colleague was the last one', async () => {
  assert.equal(await one('count.a', line('TC-MC-0012', 'WELD W-02', '10:50')), 'same_counter');
  assert.equal(await one('count.a', line('TC-MC-0012', 'WELD W-02', '09:59')), 'same_counter', 'another time does not help');
  assert.equal(await one('count.b', line('TC-MC-0012', 'WELD W-01', '09:59')), 'ตรง', 'his phone may still hold a line');
});
test('a thing nobody had seen: the first look may be followed by its condition', async () => {
  await w.db.tx(async t => {
    await t.q(`insert into ams_tag values ('TC-MC-0090', 'x', 'acc.asset', $1, null, null)`, [at('08:00')]);
    await t.q(`insert into ams_item (item_id, tag_no, name, status, plant, location, room)
               values ('M-000090', 'TC-MC-0090', 'ปั๊มน้ำ', 'พร้อมใช้', '1000', 'WELD', 'W-01')`);
    await t.q(`insert into ams_count_expected values ($1, 'M-000090', 'WELD', 'W-01', null, 'พร้อมใช้', true)`, [NO]);
  });
  assert.equal(await one('count.a', line('TC-MC-0090', 'WELD W-01', '10:55')), 'ตรง');
  assert.equal(await one('count.a', line('TC-MC-0090', 'WELD W-01', '10:56', { condition: 'ชำรุด' })), 'ตรง');
  const { lines } = ((await get('acc.asset', '/lines')) as CountThing[]).find(t => t.itemId === 'M-000090')!;
  assert.equal(lines[0].condition, 'ชำรุด');
});

test('not this item: the line about the thing that really stood there takes the place of the wrong one', async () => {
  const wrong = line(null, 'PRESS P-01', '11:00', { itemId: 'M-000007', method: 'รูป' });
  assert.equal(await one('count.b', wrong), 'ตรง');
  const find = line(null, 'PRESS P-01', '11:01', { method: 'รูป', note: 'เครื่องอัดเก่า ไม่มีป้าย', recountOf: wrong.lineId });
  assert.equal(await one('count.b', find), 'นอกทะเบียน');
  const { totals: t, areas } = (await get('acc.asset')) as RoundView;
  assert.deepEqual([t['นอกทะเบียน'], areas.find(a => a.location === 'PRESS')!.counted], [1, 0], 'the press is not counted');
  const thing = ((await get('acc.asset', '/lines')) as CountThing[]).find(x => x.itemId === 'M-000007')!;
  assert.deepEqual(thing.lines, []);
});
test('two people see one label in two places: a third one has to look', async () => {
  await send('count.a', line('TC-MC-0008', 'PRESS P-02', '11:05'));
  await send('count.b', line('TC-MC-0008', 'PRESS P-01', '11:06'));
  assert.match((await follow('acc.asset', 'TC-MC-0008')).why!, /คนที่สาม/);
  await send('count.b', line('TC-MC-0009', 'PRESS P-01', '11:07'), line('TC-MC-0009', 'PRESS P-02', '11:08'));
  assert.equal(await follow('acc.asset', 'TC-MC-0009'), undefined, 'one person who corrects himself is no riddle');
});

let lastPhotoLine: CountScan | undefined;
test('a line that a photo has to prove stays open until the photo has arrived', async () => {
  const proved = lastPhotoLine = line(null, 'OFFICE B-201', '11:15', { itemId: 'M-000047', method: 'รูป' });
  assert.equal(await one('count.c', proved), 'ตรง');
  assert.match((await follow('acc.asset', 'TC-IT-0017')).why!, /รูปยังไม่มาถึง/);
  assert.equal(await photo('count.c', proved, COUNT_FILE.seen), 200);
  assert.equal(await follow('acc.asset', 'TC-IT-0017'), undefined);
});

test('whoever ends the last area may still go into the room he has skipped', async () => {
  await send('count.a', line('TC-MC-0006', 'PRESS P-01', '11:10'), line('TC-VH-0005', 'PRESS', '11:11'));
  setNow(at('11:30'));
  await finish('count.a', 'PRESS');
  await send('count.c', line('TC-VH-0004', 'OFFICE', '13:00'));
  setNow(at('14:00'));
  await finish('count.c', 'OFFICE');
  assert.equal((await follow('acc.asset', 'TC-IT-0011')).result, 'หาไม่เจอ');
  assert.equal(await one('count.c', line('TC-IT-0011', 'OFFICE B-201', '14:05')), 'ตรง');
  assert.equal((await follow('acc.asset', 'TC-MC-0007')).result, 'หาไม่เจอ', 'the press nobody has seen');
});
test('a third person looks: the riddle is solved', async () => {
  assert.equal(await one('press.keeper', line('TC-MC-0008', 'PRESS P-02', '14:10')), 'ตรง');
  assert.equal(await follow('acc.asset', 'TC-MC-0008'), undefined);
});
test('a mistake after the count: the item is missing again, and the signature of its area comes off', async () => {
  const wrong = line(null, 'PRESS P-01', '14:15', { itemId: 'M-000007', method: 'รูป' });
  assert.equal(await one('press.keeper', wrong), 'ตรง');
  await w.db.q(`update ams_count_area set signed_by = 'prod.head', signed_at = $1 where location = 'PRESS'`, [at('14:16')]);
  const other = line(null, 'PRESS P-01', '14:17', { method: 'รูป', note: 'ไม่ใช่เครื่องนี้', recountOf: wrong.lineId });
  assert.equal(await one('press.keeper', other), 'นอกทะเบียน');
  assert.equal((await follow('acc.asset', 'TC-MC-0007')).result, 'หาไม่เจอ');
  assert.equal((await w.db.one(`select status from ams_item where item_id = 'M-000007'`))!.status, 'หาไม่เจอ');
  assert.equal((await w.db.one(`select signed_by from ams_count_area where location = 'PRESS'`))!.signed_by, null);
  const dates = await get('acc.asset', '/sap');
  assert.equal(dates.find((d: any) => d.itemId === 'M-000007').day, null, 'SAP gets no date for what nobody saw');
});

test('a find gets a label and later an item: it stays one thing', async () => {
  const before = (await totals())['นอกทะเบียน'];
  const find = line(null, 'WELD W-01', '15:00', { method: 'รูป', note: 'เครื่องเจียร' });
  await send('weld.keeper', find);
  await send('weld.keeper', line('TC-MC-0013', 'WELD W-01', '15:10', { recountOf: find.lineId }));      // a reserved number
  await send('weld.keeper', line('TC-MC-0013', 'WELD W-01', '15:11'));
  await w.db.q(`insert into ams_item (item_id, tag_no, name, status, plant, location, room)
                values ('M-000091', 'TC-MC-0013', 'เครื่องเจียร', 'พร้อมใช้', '1000', 'WELD', 'W-01')`);
  // the phone still knows what the keeper said the first time
  await send('weld.keeper', line('TC-MC-0013', 'WELD W-01', '15:20', { recountOf: find.lineId }));
  assert.equal((await totals())['นอกทะเบียน'], before + 1);
  assert.equal((await follow('acc.asset', 'TC-MC-0013')).answer, 'เป็นของในทะเบียน AMS แล้ว');
});
test('a thing of another plant: its own keeper follows it, and he may write what he has done', async () => {
  await send('weld.keeper', line('TC-VH-0099', 'WELD W-01', '15:30'));
  const mine = await follow('wh.keeper', 'TC-VH-0099');
  assert.deepEqual([mine.who, mine.mine], ['ผู้ดูแลคลังบางนา', true]);
  const note = await (await w.as('wh.keeper')).post(`/lines/${mine.lineId}/notes`, { note: 'ส่งรถไปรับพรุ่งนี้' });
  assert.equal(note.status, 200);
});
test('keepers and heads see the lines of their own areas, accounting and the auditor all of them', async () => {
  const seen = async (user: string) => {
    const { areas, follow: all } = await get(user) as RoundView;
    assert.equal(areas.length, 3, 'the totals are for everybody');
    const rooms = all.filter(f => f.want?.room || f.found.room).length;
    return [all.length, rooms, (await get(user, '/lines') as CountThing[]).length, (await get(user, '/sap')).length];
  };
  const lost = await follow('acc.asset', 'TC-IT-0015');
  const written = await (await w.as('acc.asset')).post(`/lines/${lost.lineId}/notes`, { note: 'ผู้ถือครองลาป่วย' });
  assert.equal(written.status, 200);
  const all = await seen('acc.asset');
  assert.deepEqual(await seen('auditor'), all);
  assert.deepEqual(await seen('wh.keeper'), [all[0], 1, 0, 0], 'of his own truck he sees where it stands, of the rest the names');
  assert.doesNotMatch((await follow('wh.keeper', 'TC-IT-0015')).notes[0].note, /ลาป่วย/);
  assert.match((await follow('office.keeper', 'TC-IT-0015')).notes[0].note, /ลาป่วย/);
  assert.deepEqual((await seen('office.keeper')).slice(2), [6, 5], 'a car, three machines, two chairs with one number');
});

test('a round with a phone that still holds lines closes only when accounting says so', async () => {
  await w.db.q(`update ams_count_phone set waiting = 3, done = false`);
  const { missing, follow } = (await get('acc.asset')) as RoundView;
  assert.deepEqual(missing.phones.map(p => [p.name, p.location, p.waiting, p.phones]), [['คนนับ ก', 'WELD', 3, 1]]);
  // everything else is done
  await w.db.q(`update ams_count_area set signed_by = 'prod.head', signed_at = finished_at`);
  for (const f of follow.filter(f => !f.answer)) await w.db.q(
    `insert into ams_file (line_id, kind, mime, path, added_by, added_at)
     values ($1, 'หลักฐานคืนเจ้าของ', 'image/png', 'x', 'x', $2)`, [f.lineId, at('16:00')]);
  const close = (body?: object) => post('acc.asset', `/${NO}/close`, body);
  const refused = (await close()).body;
  assert.deepEqual([refused.error, refused.detail[0].name], ['round_phones', 'คนนับ ก']);
  const [{ phone_id: phone }] = await w.db.q('select phone_id from ams_count_phone');
  assert.equal((await finish('count.a', 'WELD', phone)).finished, true);
  assert.deepEqual(((await get('acc.asset')) as RoundView).missing.phones, [], 'sent after all, long after the end of the area');
  await w.db.q(`update ams_count_phone set waiting = 3, done = false`);
  assert.equal((await close({ withoutPhones: true })).status, 200);
  const last = lastPhotoLine!;
  assert.equal(await photo('count.c', last, COUNT_FILE.seen), 200, 'the photo of a line that has counted may still come');
  assert.equal(await photo('acc.asset', last, COUNT_FILE.paper), 409, 'everything else is over');
});
