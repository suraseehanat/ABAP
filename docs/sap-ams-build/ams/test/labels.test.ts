import assert from 'node:assert/strict';
import { after, before, test } from 'node:test';
import QRCode from 'qrcode';
import { setNow } from '../server/clock.ts';
import { addFile } from '../server/files.ts';
import { linkOf, qrOf } from '../server/labels.ts';
import { routes } from '../server/routes/labels.ts';
import { tagFromScan } from '../shared/tag.ts';
import { LABEL_PHOTO, type TagRow } from '../shared/types.ts';
import { once } from '../web/pages/labels/once.ts';
import { readQr } from '../web/pages/labels/zxing.ts';
import { PHOTO, world } from './world.ts';

let w: Awaited<ReturnType<typeof world>>;
before(async () => { w = await world(routes); });
after(() => w.stop());
const post = async (user: string, path: string, body: object) => (await w.as(user)).post('/labels' + path, body);
const label = async (user: string, tag: string): Promise<TagRow> =>
  (await (await w.as(user)).get(`/labels?q=${tag}`)).body.labels[0];
const copies = (tag: string) =>
  w.db.q('select copy_no, reason, printed_by, proof from ams_tag_print where tag_no = $1 order by copy_no', [tag]);

// ---------- numbers
test('numbers go on after the ones that came with the import, each group for itself', async () => {
  const pallet = await post('acc.asset', '/reserve', { group: 'MC', count: 1, reservedFor: 'รถลากพาเลท' });
  assert.deepEqual(pallet.body.tags, ['TC-MC-0015']);
  const screens = await post('acc.asset', '/reserve', { group: 'IT', count: 2, reservedFor: 'จอภาพ' });
  assert.deepEqual(screens.body.tags, ['TC-IT-0018', 'TC-IT-0019']);
});
// PGlite runs one transaction after the other, so only a real
// PostgreSQL (TEST_DATABASE_URL, see README.md) proves this one
test('many people at once never get the same number', async () => {
  const users = await Promise.all(['weld.keeper', 'press.keeper', 'acc.asset', 'office.keeper'].map(w.as));
  const ask = { group: 'FN', count: 7, reservedFor: 'เก้าอี้' };
  const got = await Promise.all([...users, ...users, ...users].map(u => u.post('/labels/reserve', ask)));
  const tags = got.flatMap(a => a.body.tags);
  assert.equal(tags.length, 84);
  assert.equal(new Set(tags).size, 84);
});
test('a number that an old list brought along is skipped', async () => {
  await w.db.q(`insert into ams_tag values ('TC-VH-0006', 'ไฟล์เก่า', 'ams.admin', '2027-01-08', null, null)`);
  const answer = await post('acc.asset', '/reserve', { group: 'VH', count: 1, reservedFor: 'รถกระบะ' });
  assert.deepEqual(answer.body.tags, ['TC-VH-0007']);
});
test('a group with 9999 numbers says so and stores nothing', async () => {
  await w.db.q(`select setval('ams_tag_bd', 9998)`);
  const answer = await post('acc.asset', '/reserve', { group: 'BD', count: 2, reservedFor: 'โกดัง' });
  assert.deepEqual([answer.status, answer.body.error], [409, 'label_group_full']);
  assert.equal((await w.db.q(`select 1 from ams_tag where tag_no = 'TC-BD-9999'`)).length, 0);
});
test('nobody can use up a group: with 500 numbers waiting for their first label no more are given out', async () => {
  const ask = async (count: number) => (await post('weld.keeper', '/reserve', { group: 'VH', count, reservedFor: 'x' })).body;
  await ask(200);
  await ask(200);
  assert.equal((await ask(200)).error, 'label_too_many');
  assert.equal((await ask(1)).tags.length, 1);
});
test('a wrong wish is refused in words', async () => {
  const ask = async (wrong: object) =>
    (await post('acc.asset', '/reserve', { group: 'MC', count: 1, reservedFor: 'x', ...wrong })).body.error;
  assert.equal(await ask({ group: 'XX' }), 'label_group');
  assert.equal(await ask({ group: 'constructor' }), 'label_group');
  assert.equal(await ask({ count: 0 }), 'label_count');
  assert.equal(await ask({ count: '5' }), 'label_count');
  assert.equal(await ask({ reservedFor: '  ' }), 'label_purpose');
});

// ---------- printing
test('the first copy is written down once, also when the button is pressed twice', async () => {
  const keeper = await w.as('weld.keeper'), print = () => keeper.post('/labels/print', { tags: ['TC-MC-0014'], reason: 'ใบแรก' });
  const answers = await Promise.all([print(), print()]);
  assert.deepEqual(answers.map(a => a.body.copies), [[{ tagNo: 'TC-MC-0014', copyNo: 1 }], [{ tagNo: 'TC-MC-0014', copyNo: 1 }]]);
  assert.equal((await copies('TC-MC-0014')).length, 1);
  assert.equal((await label('weld.keeper', 'TC-MC-0014')).print, 'again');
  assert.equal((await label('press.keeper', 'TC-MC-0014')).print, null);
});
test('one bad number in the list and nothing is printed', async () => {
  const answer = await post('weld.keeper', '/print', { tags: ['TC-MC-0013', 'TC-MC-0777'], reason: 'ใบแรก' });
  assert.deepEqual([answer.status, answer.body.error, answer.body.detail.tag], [404, 'tag_unknown', 'TC-MC-0777']);
  assert.equal((await copies('TC-MC-0013')).length, 0);
});
test('a first copy printed on another day cannot be printed as the first again', async () => {
  const answer = await post('weld.keeper', '/print', { tags: ['TC-MC-0012'], reason: 'ใบแรก' });
  assert.deepEqual([answer.status, answer.body.error], [409, 'label_printed']);
});
test('the burnt label of the spot welder: serial number first, then copy 2 under the same number', async () => {
  setNow('2027-05-18T09:00:00+07:00');
  const print = (serialNo: string) => post('weld.keeper', '/print', { tags: ['TC-MC-0012'], reason: 'ไหม้', serialNo });
  assert.equal((await print('SW35-2611-079')).body.error, 'label_serial');
  assert.deepEqual((await print('sw35-2611-078 ')).body.copies, [{ tagNo: 'TC-MC-0012', copyNo: 2 }]);
  assert.deepEqual((await print('SW35-2611-078')).body.copies, [{ tagNo: 'TC-MC-0012', copyNo: 2 }]);
  assert.deepEqual(await copies('TC-MC-0012'), [
    { copy_no: 1, reason: 'ใบแรก', printed_by: 'ams.admin', proof: null },
    { copy_no: 2, reason: 'ไหม้', printed_by: 'weld.keeper', proof: 'serial number ตรง' }]);
  setNow('2027-01-11T08:00:00+07:00');
});
test('a chair has no serial number: somebody else has to compare the photo', async () => {
  const print = (witness?: string) => post('office.keeper', '/print', { tags: ['TC-FN-0101'], reason: 'หลุด', witness });
  assert.equal((await print()).body.error, 'label_witness');
  assert.equal((await print('คนนับ ก')).body.copies[0].copyNo, 2);
  assert.equal((await copies('TC-FN-0101'))[1].proof, 'เทียบรูปกับ คนนับ ก');
});
test('a label counts as stuck on when a photo was added after printing', async () => {
  assert.equal((await label('press.keeper', 'TC-MC-0007')).photoOn, null);
  await addFile(w.db, { itemId: 'M-000007', kind: LABEL_PHOTO.stuck }, 'image/jpeg', PHOTO, 'press.keeper');
  assert.equal((await label('press.keeper', 'TC-MC-0007')).photoOn, '2027-01-11');
});

// ---------- rights
test('labels belong to the keeper of the area', async () => {
  const press = await w.as('press.keeper');
  const answer = await press.post('/labels/print', { tags: ['TC-MC-0012'], reason: 'ไหม้', serialNo: 'a guess' });
  assert.equal(answer.body.error, 'no_right');        // and not a word about the serial number
  assert.equal((await press.get('/labels?q=TC-MC-0012')).body.total, 0);
  assert.equal((await press.get('/labels?q=TC-MC-0009')).body.total, 1);
});
test('accounting reserves but does not print, holders do neither', async () => {
  const acc = await w.as('acc.asset'), staff = await w.as('staff.061');
  assert.equal((await acc.post('/labels/print', { tags: ['TC-MC-0013'], reason: 'ใบแรก' })).status, 403);
  assert.equal((await label('acc.asset', 'TC-MC-0013')).print, null);
  assert.equal((await staff.get('/labels')).status, 403);
  assert.equal((await staff.post('/labels/reserve', { group: 'MC', count: 1, reservedFor: 'x' })).status, 403);
});
test('the answer never contains a serial number', async () => {
  const { body } = await (await w.as('weld.keeper')).get('/labels?q=SW35-2611-078');     // it can be searched for
  assert.equal(body.labels[0].tagNo, 'TC-MC-0012');
  assert.equal(body.labels[0].hasSerial, true);
  assert.ok(!JSON.stringify(body).includes('SW35'));
});

// ---------- closing
test('a cancelled order closes its number, and the number says why', async () => {
  const acc = await w.as('acc.asset');
  assert.equal((await acc.post('/labels/TC-MC-0013/close', { reason: '' })).body.error, 'label_close_reason');
  assert.equal((await acc.post('/labels/TC-MC-0013/close', { reason: 'ยกเลิกใบขอซื้อ' })).status, 200);
  assert.equal((await acc.post('/labels/TC-MC-0013/close', { reason: 'อีกครั้ง' })).body.error, 'label_closed');
  const row = await label('acc.asset', 'TC-MC-0013');
  assert.deepEqual([row.closedOn, row.closedReason], ['2027-01-11', 'ยกเลิกใบขอซื้อ']);
  assert.equal((await post('weld.keeper', '/print', { tags: ['TC-MC-0013'], reason: 'ใบแรก' })).body.error, 'label_closed');
});
test('a free number is closed by the one who reserved it, or by accounting', async () => {
  const [tag] = (await post('weld.keeper', '/reserve', { group: 'MC', count: 1, reservedFor: 'โต๊ะเชื่อม' })).body.tags;
  assert.equal((await post('wh.keeper', `/${tag}/close`, { reason: 'x' })).body.error, 'label_not_yours');
  const button = async (user: string) => (await (await w.as(user)).get('/labels?q=' + tag)).body.labels[0].close;
  assert.deepEqual([await button('wh.keeper'), await button('weld.keeper'), await button('acc.asset')], [false, true, true]);
  assert.equal((await post('weld.keeper', `/${tag}/close`, { reason: 'ยกเลิกใบขอซื้อ' })).status, 200);
});
test('a number in use cannot be closed', async () => {
  assert.equal((await (await w.as('weld.keeper')).post('/labels/TC-MC-0012/close', { reason: 'x' })).body.error, 'label_in_use');
});

// ---------- the QR
test('the QR holds the link and nothing else, with a white edge of 4 squares', async () => {
  assert.equal(linkOf('TC-MC-0012'), 'https://tag.example.com/TC-MC-0012');
  assert.equal(tagFromScan(linkOf('TC-MC-0012')), 'TC-MC-0012');
  for (const url of ['https://ams.example.com/tag', 'https://ams.example.com/tag/']) {
    process.env.AMS_TAG_URL = url;
    assert.equal(linkOf('TC-MC-0012'), 'https://ams.example.com/tag/TC-MC-0012', url);
  }
  delete process.env.AMS_TAG_URL;
  assert.match(await qrOf('TC-MC-0012'), /viewBox="0 0 41 41"/);           // 33 squares and 4 on each side: 20.5 mm
  const res = await (await w.as('staff.061')).get('/labels/TC-MC-0012/qr');
  assert.match(res.body, /^<svg/);
  assert.equal((await (await w.as('staff.061')).get('/labels/TC-MC-7777/qr')).body.error, 'tag_unknown');
});

/** What a camera would see of a label: a grey machine, the QR on it, and the troubles of a shop floor. */
function photo({ angle = 0, black = 20, white = 235, grain = 0, dirt = 0, side = 300 } = {}) {
  const size = 640, out = new Uint8ClampedArray(size * size);
  const { modules } = QRCode.create(linkOf('TC-MC-0012'), { errorCorrectionLevel: 'H' }), n = modules.size, all = n + 8;
  const cos = Math.cos(angle * Math.PI / 180), sin = Math.sin(angle * Math.PI / 180);
  const within = (x: number, y: number, edge: number) => Math.min(x, y) >= -edge && Math.max(x, y) < n + edge;
  let chance = 1;
  for (let i = 0; i < out.length; i++) {
    const dx = i % size - size / 2, dy = Math.floor(i / size) - size / 2;
    const x = (cos * dx + sin * dy) / side * all + all / 2 - 4, y = (cos * dy - sin * dx) / side * all + all / 2 - 4;
    const dark = Math.hypot(x - 21, y - 21) < dirt || (within(x, y, 0) && modules.get(Math.floor(y), Math.floor(x)));
    chance = chance * 16807 % 2147483647;
    out[i] = (!within(x, y, 4) ? (black + white) / 2 : dark ? black : white) + (chance / 2147483647 - 0.5) * 2 * grain;
  }
  return readQr(out, size, size);
}
test('a label is read when it is tilted, upside down, small, dirty, dark, or in a grainy picture', () => {
  const dark = { black: 6, white: 30, grain: 4 }, night = { black: 4, white: 18, grain: 5, side: 420 };
  for (const trouble of [{}, { angle: 25 }, { angle: 180 }, { side: 160 }, { dirt: 6 }, { grain: 50 }, dark, night])
    assert.equal(photo(trouble), 'https://tag.example.com/TC-MC-0012', JSON.stringify(trouble));
  assert.equal(photo({ dirt: 14 }), null);                                  // too much is too much, and nothing wrong is read
});
test('the same label is news once, until another one or two seconds without it', () => {
  const isNews = once();
  assert.equal(isNews('A', 0), true);
  assert.equal(isNews('A', 1900), false);
  assert.equal(isNews('A', 3800), false);                                  // still in front of the camera
  assert.equal(isNews('B', 3900), true);
  assert.equal(isNews('A', 4000), true);
  assert.equal(isNews('A', 6100), true);
  assert.equal(isNews('A', 7000, true), false);                             // paused, but still the same label
  assert.equal(isNews('B', 7100, true), false);
  assert.equal(isNews('B', 7200), true);                                    // seen while paused is not yet told
});
