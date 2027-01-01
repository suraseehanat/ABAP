// March to November 2027: the painting line is built, the forklift moves to Bangna, three things leave the
// company, and accounting confirms one month after the other. At the end the count of the year is opened.
import { LABEL_PHOTO } from '../shared/types.ts';
import { openRound } from '../server/count.ts';
import type { Db } from '../server/db.ts';
import { reprintTag } from '../server/labels.ts';
import { approve, confirm, createRequest, postRetirement } from '../server/requests.ts';
import * as forklift from './forklift.ts';
import { arrives, at, changeNumber, closeMonth, morning, nextRequest, people, photo, round, type People } from './helpers.ts';
import { itemId } from './seed.ts';

export async function november(db: Db) {
  const p = await people(db);
  /** Only the machines change from month to month. */
  const close = (moment: string, period: number, machines: number) =>
    closeMonth(db, p['acc.asset'], moment, [2027, period], [150000, machines, 40000, 4000, 2500]);

  await close('2027-03-03 14:30', 2, 141500);
  await arrives(db, p['weld.keeper'], '2027-03-10 10:00', {
    n: 13, parent: 12, tag: 'TC-MC-0013', name: 'แขนกลของเครื่องเชื่อมจุด', category: 'แขนกล', serial: 'RA06-2702-019',
    plant: '1000', location: 'WELD', room: 'W-02', asset: '200012-1', reason: 'ซื้อเข้า',
  });
  await morning(db, '2027-03-11');
  await forklift.ask(db);
  at('2027-04-01 11:00');
  await forklift.arrive(db);
  await morning(db, '2027-04-02');
  await forklift.finish(db);
  await close('2027-04-05 14:30', 3, 146500);
  await arrives(db, p['paint.keeper'], '2027-04-16 10:00', {
    n: 21, tag: 'TC-MC-0021', name: 'เตาอบสี', category: 'สายพ่นสี', serial: 'CO06-2703-011', status: 'ยังไม่ส่งมอบ',
    plant: '1000', location: 'PAINT', room: 'PT-01', asset: '400005-0', reason: 'ระหว่างติดตั้ง',
  });
  await morning(db, '2027-04-21');
  await close('2027-05-04 14:30', 4, 146500);
  await burntLabel(db, p);
  await close('2027-06-03 14:30', 5, 146500);
  await paintingLineReady(db, p);
  await sold(db, p);
  await morning(db, '2027-07-01');
  await close('2027-07-05 14:30', 6, 171500);
  await close('2027-08-03 14:30', 7, 161500);
  await scrapped(db, p);
  await morning(db, '2027-09-01');
  await close('2027-09-03 14:30', 8, 161500);
  await close('2027-10-04 14:30', 9, 157500);
  await close('2027-11-03 14:30', 10, 157500);
  await openCount(db, p);
}

/** The welding sparks have burnt the label of the spot welding
 *  machine. The serial number proves that it is this one. */
async function burntLabel(db: Db, p: People) {
  at('2027-05-18 09:00');
  await photo(db, p['weld.keeper'], 12, { kind: LABEL_PHOTO.old }, true);
  await reprintTag(db, p['weld.keeper'], 'TC-MC-0012', { reason: 'ไหม้', serialNo: 'SW35-2611-078' });
  at('2027-05-18 09:10');
  await photo(db, p['weld.keeper'], 12, { kind: LABEL_PHOTO.stuck }, true);
}

/** Production accepts booth and oven. The next day accounting confirms their new numbers in SAP. */
async function paintingLineReady(db: Db, p: People) {
  at('2027-06-14 10:00');
  await nextRequest(db, 27);
  const no = await createRequest(db, p['paint.keeper'], {
    type: 'ส่งมอบ', reason: 'สายพ่นสีพร้อมใช้', itemIds: [itemId(20), itemId(21)],
    to: { plant: '1000', location: 'PAINT', room: 'PT-01' },
  });
  at('2027-06-14 15:00');
  await approve(db, p['prod.head'], no);
  at('2027-06-15 11:00');
  await confirm(db, p['paint.keeper'], no);
  await morning(db, '2027-06-16');
  at('2027-06-16 10:00');
  await changeNumber(db, 20, '200020-0', '2027-06-15', 'settlement 100000245');
  await changeNumber(db, 21, '200021-0', '2027-06-15', 'settlement 100000245');
}

/** The MIG set goes to a dealer in used machines. */
async function sold(db: Db, p: People) {
  at('2027-06-28 10:00');
  await nextRequest(db, 31);
  const no = await createRequest(db, p['weld.keeper'],
    { type: 'ตัดออก', reason: 'ขาย ให้ Rayong Machine Trade', itemIds: [itemId(5)] });
  at('2027-06-30 16:00');
  await approve(db, p['prod.head'], no);
  at('2027-06-30 17:00');
  await postRetirement(db, p['acc.asset'], no, { sapDocNo: '1800000077', fiscalYear: 2027, effectiveOn: '2027-06-30' });
}

/** The drill press and the old notebook are destroyed on the same day. */
async function scrapped(db: Db, p: People) {
  const things = [
    { n: 6, keeper: 'press.keeper', head: 'prod.head', reason: 'ทำลาย ซ่อมไม่คุ้ม', sapDocNo: '100000266' },
    { n: 41, keeper: 'office.keeper', head: 'office.head', reason: 'ทำลาย ลบข้อมูลแล้ว', sapDocNo: '100000267' },
  ];
  await nextRequest(db, 44);
  for (const { n, keeper, head, reason, sapDocNo } of things) {
    at('2027-08-09 10:00');
    const requestNo = await createRequest(db, p[keeper], { type: 'ตัดออก', reason, itemIds: [itemId(n)] });
    await photo(db, p[keeper], n, { requestNo, kind: 'รูปก่อนทำลาย' });
    at('2027-08-17 09:00');
    await approve(db, p[head], requestNo);
    at('2027-08-31 15:00');
    await postRetirement(db, p['acc.asset'], requestNo, { sapDocNo, fiscalYear: 2027, effectiveOn: '2027-08-31' });
  }
}

/** Two counters for each area. */
async function openCount(db: Db, p: People) {
  await morning(db, '2027-11-15');
  await round(db, '2027-11-15 08:45');
  at('2027-11-15 08:50');
  await openRound(db, p['acc.asset'], { plant: '1000', areas: [
    { location: 'WELD', counters: ['count.a', 'count.b'] },
    { location: 'PRESS', counters: ['count.a', 'count.b'] },
    { location: 'PAINT', counters: ['count.a', 'count.b'] },
    { location: 'OFFICE', counters: ['count.b', 'count.c'] },
  ] });
  await nextRequest(db, 57);
}
