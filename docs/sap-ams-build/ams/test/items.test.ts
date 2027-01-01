import assert from 'node:assert/strict';
import { after, before, test } from 'node:test';
import type { Db } from '../server/db.ts';
import { routes } from '../server/routes/items.ts';
import type { Item, ItemFile, SapValue, Todo } from '../shared/types.ts';
import { assetKey } from '../story/seed.ts';
import { differences } from '../web/pages/items/compare.ts';
import { sentence } from '../web/pages/items/history.ts';
import { PDF, PHOTO, world } from './world.ts';

// number, class, cost center, location, room, holder, tag, cost, book value 31.12.2026, plan 31.12.2027
type Copy = [string, string, string, string | null, string | null, string | null, string | null, number, number, number];
const COPY: Copy[] = [
  ['110001-0', '1100', '1010', null, null, null, 'TC-BD-0001', 36000000, 18000000, 16200000],
  ['200005-0', '2000', '1010', 'WELD', 'W-01', null, 'TC-MC-0005', 600000, 120000, 0],
  ['200006-0', '2000', '1010', 'PRESS', 'P-01', null, 'TC-MC-0006', 240000, 72000, 24000],
  ['200007-0', '2000', '1010', 'PRESS', 'P-01', null, 'TC-MC-0007', 1500000, 975000, 675000],
  ['200008-0', '2000', '1010', 'PRESS', 'P-02', null, 'TC-MC-0008', 1800000, 1080000, 720000],
  ['200009-0', '2000', '1010', 'PRESS', 'P-02', null, 'TC-MC-0009', 2400000, 960000, 480000],
  ['200012-0', '2000', '1010', 'WELD', 'W-01', null, 'TC-MC-0012', 1200000, 1180000, 940000],
  ['310005-0', '3100', '1010', 'PRESS', null, null, 'TC-VH-0005', 900000, 540000, 360000],
  ['320011-0', '3200', '1040', 'OFFICE', 'B-201', null, 'TC-IT-0011', 36000, 0, 0],
  ['320015-0', '3200', '1040', 'OFFICE', 'B-201', '10000061', 'TC-IT-0015', 36000, 30000, 18000],
  ['500003-0', '5000', '1040', 'OFFICE', 'B-201', null, null, 90000, 60000, 30000],
];
async function copySap(db: Db) {
  const add = (c: Copy, area: string, type: string, day: string, nbv: number) => {
    const k = assetKey(c[0]);
    return db.q(`insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                   cost_center, plant, location, room, holder_no, tag_no, first_acq_date, apc, nbv, read_at)
                 values ($1, $2, $3, $4, $5, $6, $7, 'Text of SAP', $8, '1000', $9, $10, $11, $12, '2017-01-01', $13, $14,
                   '2027-01-12T05:00:00+07:00')`,
      [k.companyCode, k.assetNo, k.subNo, area, type, day, c[1].padStart(8, '0'), c[2].padStart(10, '0'),
        c[3], c[4], c[5], c[6], c[7], nbv]);
  };
  for (const c of COPY) {
    await add(c, '01', 'posted', '2026-12-31', c[8]);
    await add(c, '01', 'plan', '2027-12-31', c[9]);
    await add(c, '15', 'plan', '2027-12-31', c[9] + 1);
  }
}

let w: Awaited<ReturnType<typeof world>>;
const get = async (user: string, path: string) => (await w.as(user)).get(path);
const names = async (user: string, query: string) => (await get(user, `/items?${query}`)).body.items.map((i: Item) => i.itemId);
before(async () => { w = await world(routes, '2027-01-12T08:00:00+07:00'); await copySap(w.db); });
after(() => w.stop());

test('search finds a part of a Thai word, a tag, a serial number and a SAP number with or without zeros', async () => {
  for (const q of ['เชื่อมจุด', 'เครื่องเชื่อม 35', 'mc-0012', 'sw35-2611', '200012', '200012-0', '000000200012', '000000200012-0000'])
    assert.deepEqual(await names('acc.asset', 'q=' + encodeURIComponent(q)), ['M-000012'], q);
  assert.deepEqual(await names('acc.asset', 'q=%25'), []);                     // % is a character, not a wildcard
  assert.equal((await get('acc.asset', '/items?q=500003-0')).body.total, 50);
});
test('a number is found as the pages write it, with the company in front', async () => {
  for (const q of ['1000 / 200012-0', '1000/200012', ' 1000 /  000000200012-0000'])
    assert.deepEqual(await names('acc.asset', 'q=' + encodeURIComponent(q)), ['M-000012'], q);
});
test('a search of a thousand words is cut, and what the database cannot read is a wrong question', async () => {
  const start = Date.now();
  assert.equal((await get('staff.061', `/items?q=${'x+'.repeat(1000)}`)).status, 200);
  assert.ok(Date.now() - start < 10_000);
  const { status, body } = await get('staff.061', '/items?q=%00');
  assert.deepEqual([status, body.error], [400, 'bad_value']);
});
test('the list is sorted as in a Thai dictionary and its pages hold every item once', async () => {
  const pages = await Promise.all([1, 2, 3, 4].map(p => get('acc.asset', `/items?page=${p}`)));
  const items: Item[] = pages.flatMap(p => p.body.items);
  assert.deepEqual(pages.map(p => p.body.items.length), [30, 30, 2, 0]);
  assert.equal(new Set(items.map(i => i.itemId)).size, 62);
  assert.equal(items[0].name, 'เก้าอี้สำนักงาน');
  assert.equal(items.at(-1)!.name, 'อาคารโรงงานระยอง');
});
test('a blank counts in the order of names: a word on its own comes before a longer word', async () => {
  const call = (all: Record<string, string>) => Promise.all(Object.entries(all).map(([id, name]) =>
    w.db.q('update ams_item set name = $2 where item_id = $1', [id, name])));
  await call({ 'M-000008': 'ตู้ ข', 'M-000009': 'ตู้ก' });
  assert.deepEqual(await names('acc.asset', `q=${encodeURIComponent('ตู้')}`), ['M-000008', 'M-000009']);
  await call({ 'M-000008': 'เครื่องตัดเหล็ก 3 เมตร', 'M-000009': 'เครื่องพับเหล็ก 100 ตัน' });
});
test('everybody gets the list of what he may see in full', async () => {
  const expected = {
    'staff.061': 1, 'staff.074': 0, 'weld.keeper': 2, 'prod.head': 8, 'office.head': 52, 'acc.asset': 62, 'ams.admin': 62, 'auditor': 62,
  };
  for (const [user, total] of Object.entries(expected)) assert.equal((await get(user, '/items')).body.total, total, user);
});
test('filters work together', async () => {
  assert.deepEqual(await names('acc.asset', 'location=PRESS&room=P-02'), ['M-000008', 'M-000009']);
  assert.deepEqual(await names('acc.asset', 'holder=10000061'), ['M-000045']);
  assert.deepEqual(await names('acc.asset', `category=${encodeURIComponent('รถยก')}&status=${encodeURIComponent('พร้อมใช้')}`), ['M-000031']);
});
test('the same location code in two plants: with the plant the list has the things of one of them', async () => {
  await w.db.q(`insert into ams_ref_location values ('1100', 'WELD', 'Repair corner', 'ใช้อยู่')`);
  await w.db.q(`update ams_item set plant = '1100', location = 'WELD', room = null where item_id = 'M-000009'`);
  const here = await names('acc.asset', 'plant=1000&location=WELD');
  assert.deepEqual(await names('acc.asset', 'plant=1100&location=WELD'), ['M-000009']);
  assert.ok(here.includes('M-000012') && !here.includes('M-000009'));
  assert.equal((await names('acc.asset', 'location=WELD')).length, here.length + 1, 'without the plant as before');
  await w.db.q(`update ams_item set plant = '1000', location = 'PRESS', room = 'P-02' where item_id = 'M-000009'`);
  await w.db.q(`delete from ams_ref_location where plant = '1100' and location = 'WELD'`);
});
test('a sum counts a SAP number once and says where it comes from', async () => {
  const { value } = (await get('acc.asset', '/items')).body;
  assert.deepEqual(value, {
    companyCode: '1000', area: '01', valueType: 'posted', valueDate: '2026-12-31', readAt: '2027-01-11T22:00:00.000Z',
    numbers: 11, nbv: '23017000.00',
  });
  assert.equal((await get('office.keeper', '/items')).body.value.nbv, '90000.00');                 // 50 chairs are 60,000 together
});
test('a new period shows only after accounting has published it', async () => {
  await w.db.q(`insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description, apc, nbv, read_at)
                select company_code, asset_no, sub_no, area, value_type, '2027-01-31', asset_class, description, apc, 1160000, read_at
                from ams_sap_asset where asset_no = '000000200012' and value_type = 'posted'`);
  await w.db.q(`insert into ams_period values ('1000', '01', 2027, 1, '00002000', 137000, 'acc.asset', '2027-02-03T14:30:00+07:00', null)`);
  const posted = async () => (await get('weld.keeper', '/items/M-000012/values')).body.values
    .filter((v: SapValue) => v.valueType === 'posted').map((v: SapValue) => v.nbv);
  assert.deepEqual(await posted(), ['1180000.00']);
  await w.db.q(`update ams_period set published_at = '2027-02-03T14:40:00+07:00'`);
  assert.deepEqual(await posted(), ['1160000.00']);
});
test('area 15 is for accounting, and amounts never reach a holder or the administrator', async () => {
  const areas = async (u: string) => (await get(u, '/items/M-000045/values')).body.values?.map((v: SapValue) => `${v.area} ${v.valueType}`);
  assert.deepEqual(await areas('acc.asset'), ['01 posted', '01 plan', '15 plan']);
  for (const u of ['auditor', 'office.keeper', 'office.head']) assert.deepEqual(await areas(u), ['01 posted', '01 plan'], u);
  await w.db.q(`with run as (insert into ams_sync_log (started_at, finished_at, mode)
                             values ('2027-01-12T05:00:00+07:00', '2027-01-12T05:04:00+07:00', 'master') returning run_id)
                insert into ams_sap_event (company_code, asset_no, sub_no, kind, field, old_value, new_value, event_date, amount, run_id)
                select '1000', '000000320015', '0000', 'ราคาทุนเปลี่ยน', 'apc', '30000.00', '36000.00', '2026-07-01', 36000, run_id from run`);
  for (const u of ['staff.061', 'ams.admin']) {
    assert.equal((await get(u, '/items/M-000045/values')).body.error, 'item_no_money');
    const said = JSON.stringify(await Promise.all(
      ['/items', '/items/M-000045', '/items/M-000045/history', '/tags/TC-IT-0015'].map(p => get(u, p))));
    assert.doesNotMatch(said, /36000|30000|18000|"nbv"|"amount"/, u);
  }
  assert.match(JSON.stringify((await get('office.keeper', '/items/M-000045/history')).body), /36000/);
});
test('a label of another area tells what it is, where it stands and whom to ask', async () => {
  const other = (await get('office.keeper', '/tags/TC-MC-0012')).body;
  assert.deepEqual(Object.keys(other).filter(k => other[k] != null).sort(),
    ['itemId', 'keeper', 'location', 'may', 'name', 'plant', 'status', 'tagNo']);
  assert.equal(other.may.see, false);
  for (const part of ['history', 'files', 'values'])
    assert.equal((await get('office.keeper', `/items/M-000012/${part}`)).body.error, 'item_hidden');
  const say = async (tag: string) => (await get('weld.keeper', '/tags/' + tag)).body.error;
  assert.deepEqual([await say('TC-MC-0013'), await say('TC-MC-9999'), await say('hello')], ['tag_reserved', 'tag_unknown', 'bad_number']);
});
test('the keeper of an item is who looks after it today, and nobody who has left', async () => {
  const keeper = async () => (await get('acc.asset', '/items/M-000012')).body.keeper;
  const role = (from: string, to: string | null) => w.db.q(
    `update ams_user_role set valid_from = $1, valid_to = $2 where user_id = 'weld.keeper'`, [from, to]);
  await role('2027-01-11', '2027-01-12');
  assert.equal(await keeper(), 'ผู้ดูแลพื้นที่เชื่อม', 'his last day');
  await role('2027-01-11', '2027-01-11');
  assert.equal(await keeper(), '-', 'over since yesterday');
  await role('2027-01-13', null);
  assert.equal(await keeper(), '-', 'he starts tomorrow');
  await role('2027-01-11', null);
  await w.db.q(`update ams_user set active = false where user_id = 'weld.keeper'`);
  assert.equal(await keeper(), '-', 'he has left the company');
  await w.db.q(`update ams_user set active = true where user_id = 'weld.keeper'`);
});
test('the photo of the whole machine is open to all, every other file only to those who see the item', async () => {
  const keeper = await w.as('weld.keeper'), kind = (k: string) => `/items/M-000012/files?kind=${encodeURIComponent(k)}`;
  const about = '&doc_no=EW-6912-0045&doc_date=2026-12-08';
  const whole = (await keeper.post(kind('รูปทั้งเครื่อง'), PHOTO, 'image/jpeg')).body.fileId;
  const invoice = (await keeper.post(kind('ใบกำกับภาษี') + about, PDF, 'application/pdf')).body.fileId;
  assert.equal((await get('office.keeper', '/items/M-000012')).body.photo, whole);
  assert.equal((await get('office.keeper', `/files/${whole}`)).status, 200);
  assert.equal((await get('office.keeper', `/files/${invoice}`)).status, 403);
  assert.deepEqual((await keeper.get('/items/M-000012/files')).body.map((f: ItemFile) => [f.kind, f.docNo, f.docDate]),
    [['ใบกำกับภาษี', 'EW-6912-0045', '2026-12-08'], ['รูปทั้งเครื่อง', null, null]]);
  assert.equal((await (await w.as('auditor')).post(kind('รูปป้าย'), Buffer.from('x'), 'image/jpeg')).status, 403);
  for (const type of ['text/html', 'constructor', 'image/png'])                   // the last one is a JPEG that says it is a PNG
    assert.equal((await keeper.post(kind('รูปป้าย'), PHOTO, type)).body.error, 'bad_file', type);
  assert.deepEqual([(await keeper.get('/files/99999')).status, (await keeper.get('/files/abc')).status], [404, 404]);
  // an invoice under a name of its own would be open to people who may not see amounts
  assert.equal((await keeper.post(kind('ใบกำกับภาษี 2'), PDF, 'application/pdf')).body.error, 'item_file_kind');
});
test('an invoice tells what the item has cost, so only people who may see amounts can open it', async () => {
  const invoice = `/items/M-000045/files?kind=${encodeURIComponent('ใบกำกับภาษี')}`;
  const { fileId } = (await (await w.as('acc.asset')).post(invoice, PDF, 'application/pdf')).body;
  const opens = async (user: string) => {
    const kinds = (await get(user, '/items/M-000045/files')).body.map((f: ItemFile) => f.kind);
    return [kinds.length, (await get(user, `/files/${fileId}`)).body.error];
  };
  for (const user of ['staff.061', 'ams.admin']) assert.deepEqual(await opens(user), [0, 'item_no_money'], user);
  for (const user of ['office.keeper', 'office.head', 'auditor']) assert.deepEqual(await opens(user), [1, undefined], user);
});
test('a correction leaves a trail, goes to SAP when SAP keeps the field, and can be sent twice', async () => {
  const keeper = await w.as('weld.keeper');
  const body = { serialNo: { was: 'MG-2212-114', now: 'MG-2212-141' }, warrantyEnd: { was: null, now: '2027-12-31' } };
  assert.equal((await keeper.post('/items/M-000005', body)).body.serialNo, 'MG-2212-141');
  assert.equal((await keeper.post('/items/M-000005', body)).status, 200);
  assert.deepEqual(await w.db.q(`select field, old_value, new_value, changed_by from ams_audit where row_key = 'M-000005' order by field`), [
    { field: 'serial_no', old_value: 'MG-2212-114', new_value: 'MG-2212-141', changed_by: 'weld.keeper' },
    { field: 'warranty_end', old_value: null, new_value: '2027-12-31', changed_by: 'weld.keeper' }]);
  assert.deepEqual(await w.db.q(`select kind, payload from ams_outbox`), [{ kind: 'เลขป้ายและ serial number', payload: { serial_no: 'MG-2212-141' } }]);
  assert.equal((await keeper.get('/items/M-000005')).body.sending, 'รอส่ง');
});
test('a serial number too long for SAP stays in AMS, and the one that waits is not sent either', async () => {
  const keeper = await w.as('weld.keeper'), waits = `select payload from ams_outbox where status = 'รอส่ง'`;
  await keeper.post('/items/M-000005', { serialNo: { was: 'MG-2212-141', now: 'MG-2212-1144' } });
  assert.deepEqual((await w.db.q(waits)).map(m => m.payload), [{ serial_no: 'MG-2212-1144' }]);
  await keeper.post('/items/M-000005', { serialNo: { was: 'MG-2212-1144', now: 'MG-2212-114-REV-B-0001' } });
  assert.deepEqual(await w.db.q(waits), []);
  await keeper.post('/items/M-000005', { serialNo: { was: 'MG-2212-114-REV-B-0001', now: 'MG-2212-141' } });
  await w.db.q(`delete from ams_outbox where status = 'ยกเลิก'`);
});
test('only the four fields can be corrected, everything else needs a request', async () => {
  const change = { status: { was: 'พร้อมใช้', now: 'ตัดออกแล้ว' }, room: { was: 'W-01', now: 'W-02' }, constructor: { now: 'x' } };
  const item = (await (await w.as('weld.keeper')).post('/items/M-000012', change)).body;
  assert.deepEqual([item.status, item.room], ['พร้อมใช้', 'W-01']);
});
test('of two keepers who correct the same field at once, one is told to look again', async () => {
  const keepers = [await w.as('press.keeper'), await w.as('press.keeper')], was = 'เครื่องพับเหล็ก 100 ตัน';
  const answers = await Promise.all(keepers.map((k, n) => k.post('/items/M-000009', { name: { was, now: `เครื่องพับเหล็ก ${n}` } })));
  assert.deepEqual(answers.map(x => x.body.error).sort(), ['item_changed', undefined]);
});
test('a correction is refused with a reason', async () => {
  const say = async (user: string, id: string, body: unknown) => (await (await w.as(user)).post('/items/' + id, body)).body.error;
  assert.equal(await say('weld.keeper', 'M-000012', { name: { was: 'เครื่องเชื่อมจุด 35 kVA', now: '  ' } }), 'item_name_needed');
  assert.equal(await say('weld.keeper', 'M-000012', { warrantyEnd: { was: null, now: '2027-02-30' } }), 'item_bad_date');
  assert.equal(await say('weld.keeper', 'M-000012', { serialNo: { was: 'SW35-2611-078', now: 'S'.repeat(31) } }), 'item_bad_value');
  assert.equal(await say('weld.keeper', 'M-000012', { name: { was: 'เครื่องเชื่อมจุด 35 kVA', now: { a: 1 } } }), 'item_bad_value');
  assert.equal(await say('weld.keeper', 'M-000007', { name: { was: 'x', now: 'y' } }), 'item_hidden');
  assert.equal(await say('acc.asset', 'M-000012', {}), 'no_right');
  assert.equal(await say('weld.keeper', 'M-999999', {}), 'item_not_found');
});
test('a retired item is still found by its SAP number and can only be read', async () => {
  await w.db.q(`update ams_item set status = 'ตัดออกแล้ว' where item_id = 'M-000006'`);
  await w.db.q(`update ams_sap_link set valid_to = '2027-01-11' where item_id = 'M-000006'`);
  assert.deepEqual(await names('press.keeper', 'q=200006'), ['M-000006']);
  assert.equal((await names('press.keeper', 'status=' + encodeURIComponent('ยังไม่ตัดออก'))).includes('M-000006'), false);
  const item = (await get('press.keeper', '/items/M-000006')).body;
  assert.deepEqual([item.number.assetNo, item.number.validTo], ['000000200006', '2027-01-11']);
  assert.deepEqual(item.may, { see: true, money: true, correct: false, move: false, handOver: false, writeOff: false, attach: false });
  const change = await (await w.as('press.keeper')).post('/items/M-000006', { name: { was: 'เครื่องเจาะ', now: 'x' } });
  assert.equal(change.body.error, 'item_closed');
});
test('the history is one line of time in words, newest first', async () => {
  await w.db.q(`insert into ams_request (request_no, type, status, reason, to_plant, to_location, to_room, requested_by, requested_on)
                values ('RQ-2027-0015', 'ย้ายที่', 'เสร็จ', 'จัดสายงานใหม่', '1000', 'WELD', 'W-02', 'weld.keeper', '2027-02-11')`);
  await w.db.q(`insert into ams_request_item values ('RQ-2027-0015', 'M-000012', null)`);
  await w.db.q(`insert into ams_move (item_id, from_plant, from_location, from_room, to_plant, to_location, to_room, moved_on, recorded_at, request_no)
                values ('M-000012', '1000', 'WELD', 'W-01', '1000', 'WELD', 'W-02', '2027-02-15', '2027-02-15T14:50:00+07:00', 'RQ-2027-0015')`);
  assert.deepEqual((await get('weld.keeper', '/items/M-000012/history')).body.map((l: any) => [l.on, sentence(l)]), [
    ['2027-02-15', 'ย้ายจาก WELD / W-01 ไป WELD / W-02'],
    ['2027-02-11', 'ขอย้ายที่ เหตุผล จัดสายงานใหม่ สถานะ เสร็จ'],
    ['2027-01-11', 'พิมพ์ป้าย TC-MC-0012 ใบแรก'],
    ['2026-12-09', 'ที่ตั้งแรกคือ WELD / W-01'],
    ['2026-12-09', 'รับของ'],
    ['2026-12-09', 'ใช้เลข SAP 200012-0 (ซื้อเข้า)'],
  ]);
});
test('events of SAP are told in words, with numbers and dates as people write them', () => {
  const say = (kind: string, field: string | null, from: string | null, to: string | null, amount: string | null = null) =>
    sentence({ kind, field, from, to, amount, on: '2027-03-01', at: null, ref: '200012-0', note: null, by: null, source: 'SAP' });
  assert.equal(say('ที่ตั้งเปลี่ยน', 'room', 'W-02', 'W-01'), 'ห้องใน SAP เปลี่ยนจาก W-02 เป็น W-01');
  assert.equal(say('cost center เปลี่ยน', 'cost_center', '0000001010', '0000001030'), 'cost center ใน SAP เปลี่ยนจาก 1010 เป็น 1030');
  assert.equal(say('จำนวนเปลี่ยน', 'quantity', '50.000', '45.000'), 'จำนวนใน SAP เปลี่ยนจาก 50 เป็น 45');
  assert.equal(say('มีมูลค่า', 'first_acq_date', null, '2027-03-10', '360000.00'), 'มีมูลค่า ราคาทุน 360,000.00 บาท');
  assert.equal(say('มีมูลค่า', 'first_acq_date', null, '2027-03-10'), 'มีมูลค่า');                      // for a holder
});
test('the page shows where AMS and SAP differ, but not for 50 chairs or while accounting is at work', () => {
  const at = { plant: '1000', location: 'WELD', room: 'W-02', holderNo: null, tagNo: 'TC-MC-0012', serialNo: '0815' };
  const item = { ...at, number: { items: 1 }, sap: { ...at, room: 'W-01', serialNo: '000000000000000815', assetClass: '00002000' } } as any;
  assert.deepEqual(differences(item), [{ field: 'room', ams: 'W-02', sap: 'W-01' }]);
  assert.deepEqual(differences({ ...item, number: { items: 50 } }), []);
  assert.deepEqual(differences({ ...item, openRequest: { requestNo: 'RQ-2027-0022', type: 'ย้ายที่', status: 'รอบัญชี' } }), []);
});
test('pickers offer only codes that are in use', async () => {
  await w.db.q(`insert into ams_ref_location values ('1000', 'NEW', 'Not opened yet', 'ใหม่ รอเปิดใช้')`);
  const { locations, plants, categories } = (await get('staff.061', '/places')).body;
  assert.deepEqual(locations.map((l: any) => l.location), ['OFFICE', 'PAINT', 'PRESS', 'WELD', 'WH01']);
  assert.deepEqual(locations.find((l: any) => l.location === 'WELD').rooms, ['W-01', 'W-02']);
  assert.deepEqual([plants.length, categories[0]], [2, 'เก้าอี้']);
});

const waiting = async (user: string) => (await get(user, '/todo')).body.map((t: Todo) => `${t.title} ${t.count}`);
test('a request waits for the head, then for the destination, and the asker always sees where it stands', async () => {
  await w.db.q(`insert into ams_request (request_no, type, status, reason, to_plant, to_location, to_room, requested_by, requested_on)
                values ('RQ-2027-0020', 'ย้ายที่', 'รออนุมัติ', 'ซ่อมพื้น', '1000', 'PRESS', 'P-01', 'weld.keeper', '2027-01-12')`);
  await w.db.q(`insert into ams_request_item values ('RQ-2027-0020', 'M-000005', null)`);
  assert.deepEqual([await waiting('prod.head'), await waiting('office.head'), await waiting('press.keeper')], [['อนุมัติคำขอ 1'], [], []]);
  assert.deepEqual(await waiting('weld.keeper'), ['คำขอของฉัน รอหัวหน้าแผนกอนุมัติ 1']);
  await w.db.q(`update ams_request set approved_by = 'prod.head', approved_on = '2027-01-12' where request_no = 'RQ-2027-0020'`);
  assert.deepEqual([await waiting('prod.head'), await waiting('press.keeper')], [[], ['รับมอบของ 1']]);
  assert.deepEqual(await waiting('weld.keeper'), ['คำขอของฉัน รอปลายทางรับของ 1']);
  assert.match(sentence((await get('weld.keeper', '/items/M-000005/history')).body.find((l: any) => l.ref === 'RQ-2027-0020')), /สถานะ รอรับของ$/);
});
test('conflicts, counting and SAP problems reach the people who can solve them', async () => {
  await w.db.q(`insert into ams_conflict (item_id, field, ams_value, sap_value, found_at) values
                ('M-000012', 'room', 'W-02', 'W-01', '2027-01-08T05:00:00+07:00'),
                ('M-000045', 'holder_no', '10000061', '10000074', '2027-01-12T05:00:00+07:00')`);
  await w.db.q(`insert into ams_count_round (round_no, plant, status, opened_by, opened_at)
                values ('CR-2027-01', '1000', 'กำลังนับ', 'acc.asset', '2027-01-12T07:00:00+07:00')`);
  await w.db.q(`insert into ams_count_area (round_no, location, counter) values ('CR-2027-01', 'WELD', '{count.a,count.b}')`);
  await w.db.q(`insert into ams_count_expected values ('CR-2027-01', 'M-000012', 'WELD', 'W-01', null, 'พร้อมใช้'), ('CR-2027-01', 'M-000005', 'WELD', 'W-01', null, 'พร้อมใช้')`);
  assert.deepEqual(await waiting('count.a'), ['ตรวจนับพื้นที่ WELD 2']);
  await w.db.q(`insert into ams_count_area (round_no, location, counter) values ('CR-2027-01', 'PAINT', '{count.c}')`);
  assert.deepEqual(await waiting('count.c'), ['PAINT นับครบแล้ว เหลือกดจบพื้นที่ null'], 'no number: there is only the button to press');
  await w.db.q(`delete from ams_count_area where location = 'PAINT'`);
  assert.deepEqual(await waiting('office.head'), ['ตรวจข้อมูลที่ไม่ตรงกับ SAP 1']);
  assert.deepEqual((await get('weld.keeper', '/todo')).body[0], { title: 'ตรวจข้อมูลที่ไม่ตรงกับ SAP', path: '/conflicts', count: 1, urgent: true });
  assert.deepEqual(await waiting('ams.admin'), ['ที่ตั้งใหม่จาก SAP รอเปิดใช้ 1']);      // the one of the test above
  await w.db.q(`update ams_conflict set decision = 'AMS ถูก' where field = 'room'`);
  assert.equal((await waiting('weld.keeper')).some((t: string) => t.startsWith('ตรวจข้อมูล')), false);   // decided, no work any more
  await w.db.q(`update ams_count_area set finished_at = '2027-01-12T08:00:00+07:00'`);
  await w.db.q(`update ams_count_round set status = 'ตามของ', locked_at = '2027-01-12T07:10:00+07:00'`);
  await w.db.q(`insert into ams_count_line (line_id, round_no, item_id, result, counted_by, counted_at, received_at)
                select gen_random_uuid(), 'CR-2027-01', item_id, case item_id when 'M-000005' then 'หาไม่เจอ' else 'ตรง' end, 'count.a', now(), now()
                from ams_count_expected`);
  assert.ok((await waiting('weld.keeper')).includes('ตามของที่นับแล้วไม่ตรง 1'));
  await w.db.q(`update ams_count_expected set holder_no = '10000061' where item_id = 'M-000005'`);
  assert.deepEqual(await waiting('staff.061'), ['ถ่ายรูปของที่คุณถือ ตอนนับไม่มีใครเห็น 1']);
  assert.equal((await waiting('prod.head')).some((t: string) => t.startsWith('เซ็น')), false);      // first the missing one
  await w.db.q(`insert into ams_count_line (line_id, round_no, item_id, result, counted_by, counted_at, received_at, recount_of)
                select gen_random_uuid(), round_no, item_id, 'ตรง', 'count.b', now(), now(), line_id from ams_count_line where result = 'หาไม่เจอ'`);
  assert.deepEqual(await waiting('prod.head'), ['เซ็นผลนับของพื้นที่ 1']);
  await w.db.q(`update ams_outbox set status = 'SAP ไม่รับ'`);
  await w.db.q(`insert into ams_sync_log (started_at, finished_at, mode, error) values ('2027-01-12T06:00:00+07:00', '2027-01-12T06:01:00+07:00', 'master', 'SAP down')`);
  const always = ['ที่ตั้งใหม่จาก SAP รอเปิดใช้ 1', 'อ่านจาก SAP ไม่สำเร็จ 1'];
  assert.deepEqual((await waiting('ams.admin')).sort(), ['แก้รายการที่ SAP ไม่รับ 1', ...always].sort());
  await w.db.q(`update ams_outbox set status = 'รอส่ง', created_at = '2027-01-12T05:00:00+07:00', effective_on = '2027-01-12'`);
  assert.deepEqual((await waiting('ams.admin')).sort(), ['รายการที่ค้างส่งเกินหนึ่งชั่วโมง 1', ...always].sort());
  await w.db.q(`insert into ams_freeze (company_code, reason, starts_at) values ('1000', 'ปิดปี', '2027-01-12T05:30:00+07:00')`);
  assert.deepEqual((await waiting('ams.admin')).sort(), ['ปลดงดส่งเมื่อเรื่องจบแล้ว 1', ...always].sort());
});
