// The count CR-2027-01 of plant 1000: 61 things, two
// counters for each area, five days of looking for the rest.
import { createHash } from 'node:crypto';
import { COUNT_FILE, type CountScan, type User } from '../shared/types.ts';
import { now } from '../server/clock.ts';
import { addLines, closeRound, finishArea, signArea, startRound } from '../server/count.ts';
import { addLineFile, addNote } from '../server/count-follow.ts';
import type { Db } from '../server/db.ts';
import { printTags, reserveTags } from '../server/labels.ts';
import { approve, confirm, createRequest, postRetirement } from '../server/requests.ts';
import { at, morning, people, round, sim, stickOn } from './helpers.ts';
import { picture } from './picture.ts';
import { addItem, itemId } from './seed.ts';

const NO = 'CR-2027-01', MOVE = 'RQ-2027-0057';
const LOST_CHAIRS = [112, 113, 127, 138, 144];
const CHAIRS = Array.from({ length: 50 }, (_, i) => 101 + i).filter(n => !LOST_CHAIRS.includes(n));

/** The number a phone would make up. Here it comes from the
 *  name of the line, so it is the same in every run. */
const lineId = (name: string) => {
  const hex = createHash('sha256').update(name).digest('hex');
  return [hex.slice(0, 8), hex.slice(8, 12), hex.slice(12, 16), hex.slice(16, 20), hex.slice(20, 32)].join('-');
};
/** One line of a phone. A refused line stops the story, on the phone it would only turn red. */
async function count(db: Db, by: User, name: string, line: Partial<CountScan>) {
  const [answer] = await addLines(db, by, NO, [{
    lineId: lineId(name), roundNo: NO, itemId: null, tagNo: null, location: null, room: null,
    condition: 'ใช้งานอยู่', method: 'สแกน', countedAt: now().toISOString(), ...line,
  }]);
  if (answer.refused) throw new Error(`The line ${name} was refused: ${answer.refused}`);
  return lineId(name);
}
/** Labels scanned one after the other in one room. */
async function scan(db: Db, by: User, location: string, room: string | null, things: number[]) {
  for (const n of things)
    await count(db, by, `scan ${n} ${location}`, { itemId: itemId(n), tagNo: await tagOf(db, n), location, room });
}
const tagOf = async (db: Db, n: number): Promise<string> =>
  (await db.one('select tag_no from ams_item where item_id = $1', [itemId(n)]))!.tag_no;
const photo = (tag?: string, serial?: string) => ({ key: null, mime: 'image/png', data: picture({ tag, serial }) });

/** 24 November, 17:00: the list is locked. */
export async function lockList(db: Db) {
  const p = await people(db);
  await morning(db, '2027-11-24');
  at('2027-11-24 17:00');
  await startRound(db, p['acc.asset'], NO);
  await morning(db, '2027-11-25');
  await round(db, '2027-11-25 08:00');
}

/** 25 November: the two halls in the morning, then the
 *  painting area. A grinder without a label stands in W-01. */
export async function countHalls(db: Db) {
  const p = await people(db);
  at('2027-11-25 09:40');
  await scan(db, p['count.a'], 'WELD', 'W-02', [12, 13]);
  at('2027-11-25 10:05');
  const grinder = await count(db, p['count.a'], 'grinder', {
    location: 'WELD', room: 'W-01', method: 'รูป', note: 'เครื่องเจียร ไม่มีป้าย',
  });
  await addLineFile(db, p['count.a'], grinder, { kind: COUNT_FILE.seen, ...photo() });
  at('2027-11-25 10:20');
  await finishArea(db, p['count.a'], NO, 'WELD');
  at('2027-11-25 11:00');
  await scan(db, p['count.b'], 'PRESS', 'P-01', [7]);
  await scan(db, p['count.b'], 'PRESS', 'P-02', [8, 9]);
  at('2027-11-25 11:30');
  await finishArea(db, p['count.b'], NO, 'PRESS');
  await round(db, '2027-11-25 14:00');
  at('2027-11-25 14:10');
  await scan(db, p['count.a'], 'PAINT', 'PT-01', [20, 21]);
}

/** The compressor stands in the wrong area. The next day
 *  the office is counted, and six things are missing. */
export async function countOffice(db: Db) {
  const p = await people(db);
  at('2027-11-25 14:20');
  await scan(db, p['count.a'], 'PAINT', 'PT-01', [14]);
  at('2027-11-25 14:40');
  await finishArea(db, p['count.a'], NO, 'PAINT');
  at('2027-11-26 09:30');
  await scan(db, p['count.b'], 'OFFICE', null, [30]);
  await scan(db, p['count.b'], 'OFFICE', 'B-201', [47, ...CHAIRS]);
  at('2027-11-26 16:40');
  await finishArea(db, p['count.b'], NO, 'OFFICE');
  at('2027-11-26 17:10');
  await createRequest(db, p['weld.keeper'], {
    type: 'ย้ายที่', reason: 'พื้นที่พ่นสียกไปใช้ รู้จากการตรวจนับ', itemIds: [itemId(14)],
    to: { plant: '1000', location: 'PAINT', room: 'PT-01' },
  });
  const line = await missingLines(db);
  await addNote(db, p['office.keeper'], line(45), 'ผู้ถือครองอยู่นอกสถานที่ รอรูป');
  for (const n of LOST_CHAIRS) await addNote(db, p['office.keeper'], line(n), 'กำลังค้น');
  await addNote(db, p['acc.asset'], lineId('grinder'), 'กำลังหาใบกำกับภาษี');
  await morning(db, '2027-11-29');
  await round(db, '2027-11-29 08:15');
}
async function missingLines(db: Db): Promise<(n: number) => string> {
  const rows = await db.q(`select item_id, line_id from ams_count_line where result = 'หาไม่เจอ'`);
  return n => rows.find(r => r.item_id === itemId(n))!.line_id;
}

/** 29 November to 1 December: every line gets its answer, the heads sign, accounting closes the round. */
export async function followUp(db: Db) {
  const p = await people(db), line = await missingLines(db);
  at('2027-11-29 09:30');
  await approve(db, p['prod.head'], MOVE);
  at('2027-11-29 10:00');
  // nobody knows the day, so it is the day it was found
  await confirm(db, p['paint.keeper'], MOVE, '2027-11-25');
  await round(db, '2027-11-29 10:15');
  at('2027-11-29 10:20');
  await addLineFile(db, p['staff.074'], line(45), { kind: COUNT_FILE.holder, ...photo('TC-IT-0015', 'NB14-2606-815') });
  at('2027-11-29 10:30');
  await count(db, p['office.keeper'], 'notebook again', { itemId: itemId(45), method: 'รูป', condition: null });

  await writeOffChairs(db);
  await grinderGetsLabel(db);
  await morning(db, '2027-12-01');
  at('2027-12-01 10:00');
  for (const location of ['WELD', 'PRESS', 'PAINT']) await signArea(db, p['prod.head'], NO, location);
  await signArea(db, p['office.head'], NO, 'OFFICE');
  await round(db, '2027-12-01 14:45');
  at('2027-12-01 14:55');
  await closeRound(db, p['acc.asset'], NO);
}
async function writeOffChairs(db: Db) {
  const p = await people(db);
  await sim('day', { date: '2027-11-30' });
  at('2027-11-30 10:00');
  const no = await createRequest(db, p['office.keeper'],
    { type: 'ตัดออก', reason: 'หาย ค้นทุกพื้นที่แล้วไม่พบ', itemIds: LOST_CHAIRS.map(itemId) });
  at('2027-11-30 14:00');
  await approve(db, p['office.head'], no);
  at('2027-11-30 16:00');
  await postRetirement(db, p['acc.asset'], no, { sapDocNo: '100000289', fiscalYear: 2027, effectiveOn: '2027-11-30' });
}
/** Accounting has found the invoice: it was too cheap for
 *  the register. So it gets a label, but no SAP number. */
async function grinderGetsLabel(db: Db) {
  const p = await people(db);
  at('2027-11-30 11:00');
  const [tag] = await reserveTags(db, p['acc.asset'], { group: 'MC', count: 1, reservedFor: 'เครื่องเจียรจากรอบนับ CR-2027-01' });
  at('2027-11-30 13:30');
  await printTags(db, p['weld.keeper'], [tag], 'ใบแรก');
  await db.tx(t => addItem(t, {
    n: 22, tag, name: 'เครื่องเจียร', category: 'เครื่องเจียร', serial: 'BG08-2405-066', noSap: 'ลงเป็นค่าใช้จ่าย',
    plant: '1000', location: 'WELD', room: 'W-01', received: '2027-11-30',
  }));
  at('2027-11-30 13:40');
  await stickOn(db, p['weld.keeper'], 22);
  await count(db, p['weld.keeper'], 'grinder with its label',
    { itemId: itemId(22), tagNo: tag, location: 'WELD', room: 'W-01', recountOf: lineId('grinder') });
}

/** Somebody has the press brake open, and class 5000 does not take a counting date yet. */
export async function sendDates(db: Db) {
  await sim('lock', { asset: '200009-0', user: 'AAUSER01' });
  await round(db, '2027-12-01 15:00');
  await round(db, '2027-12-01 15:15');
}
