// January to March 2027: the first reading, the first month, one machine that moves, and an accountant who types it back.
import { SEEN_PHOTO } from '../shared/types.ts';
import { decide, see } from '../server/conflict-steps.ts';
import type { Db } from '../server/db.ts';
import { addFreeze, releaseFreeze } from '../server/freezes.ts';
import { closeTag, reserveTags } from '../server/labels.ts';
import { approve, confirm, createRequest } from '../server/requests.ts';
import { readCodes } from '../server/jobs/codes.ts';
import { readAll } from '../server/jobs/sync.ts';
import { arrives, at, changeNumber, closeMonth, morning, nextRequest, people, photo, round, sim, stickOn } from './helpers.ts';
import { itemId } from './seed.ts';

const MACHINE = '200012-0';                           // the spot welding machine, M-000012

/** 12 January, 05:00: AMS sees the register of SAP for the first time. */
export async function firstReading(db: Db) {
  await sim('reset');
  await sim('day', { date: '2027-01-12' });
  at('2027-01-12 05:00');
  for (const read of [readAll, readCodes]) {
    const { error } = await read(db);
    if (error) throw new Error(`The first reading failed: ${error}`);
  }
}

export async function january(db: Db) {
  const p = await people(db);
  at('2027-01-12 09:00');                             // the labels are on the machines, the photos say so
  const keepers = { 'weld.keeper': [5, 12], 'press.keeper': [6, 7, 8, 9, 31], 'office.keeper': [30, 41, 45, 47] };
  for (const [keeper, things] of Object.entries(keepers)) for (const n of things) await stickOn(db, p[keeper], n);
  await closeMonth(db, p['acc.asset'], '2027-01-13 10:00', [2026, 12], [150000, 129000, 15000, 1000, 2500]);
  await closeOldYear(db);
  await arrives(db, p['weld.keeper'], '2027-01-20 14:00', {      // its number was reserved on 5 January, with the order
    n: 14, tag: 'TC-MC-0014', name: 'เครื่องอัดลม 15 kW', category: 'เครื่องอัดลม', serial: 'AC15-2701-052',
    plant: '1000', location: 'WELD', room: 'W-01', asset: '200013-0', reason: 'ซื้อเข้า',
  });
  await morning(db, '2027-01-21');                    // SAP has 320017-0 instead of 200015-0

  at('2027-01-29 10:00');
  await nextRequest(db, 9);
  const no = await createRequest(db, p['staff.061'],
    { type: 'ส่งมอบ', reason: 'เปลี่ยนคนใช้เครื่อง', itemIds: [itemId(45)], to: { holderNo: '10000074' } });
  at('2027-02-01 09:00');
  await approve(db, p['office.head'], no);
  at('2027-02-01 10:30');
  await confirm(db, p['staff.074'], no);
  await sim('day', { date: '2027-02-01' });
  await round(db, '2027-02-01 10:45');

  await morning(db, '2027-02-03');
  at('2027-02-03 10:00');
  await changeNumber(db, 47, '320017-0', '2027-01-20', 'โอนเพราะผิด class');
  await round(db, '2027-02-03 14:15');
  await closeMonth(db, p['acc.asset'], '2027-02-03 14:30', [2027, 1], [150000, 137000, 40000, 4000, 2500]);
  await nextRequest(db, 15);                          // whoever asks for something in this scene gets the number of the book
}
/** Accounting closes 2026. In the meantime AMS sends nothing, and afterwards no move into 2026. */
async function closeOldYear(db: Db) {
  const p = await people(db);
  at('2027-01-14 18:00');
  await addFreeze(db, 'ปิดปี', null);
  at('2027-01-15 16:00');
  const { id } = (await db.one('select freeze_id as id from ams_freeze where released_at is null'))!;
  await releaseFreeze(db, p['ams.admin'], id, 2026);
}
// ---------- RQ-2027-0015: the spot welding machine goes from W-01 to W-02
const MOVE = 'RQ-2027-0015';

export async function ask(db: Db) {
  const p = await people(db);
  await morning(db, '2027-02-11');
  await round(db, '2027-02-11 10:15');
  at('2027-02-11 10:20');
  await createRequest(db, p['weld.keeper'], {
    type: 'ย้ายที่', reason: 'จัดสายเชื่อมใหม่', itemIds: [itemId(12)], plannedOn: '2027-02-15',
    to: { plant: '1000', location: 'WELD', room: 'W-02' },
  });
}
export async function approveMove(db: Db) {
  const p = await people(db);
  await morning(db, '2027-02-12');
  await round(db, '2027-02-12 09:00');
  at('2027-02-12 09:10');
  await approve(db, p['prod.head'], MOVE);
}
export async function receiveMachine(db: Db) {
  const p = await people(db);
  await morning(db, '2027-02-15');
  await round(db, '2027-02-15 15:00');
  at('2027-02-15 15:05');
  await confirm(db, p['weld.keeper'], MOVE);
}
/** Somebody has the asset open, then the answer gets lost, then SAP says: done already. */
export async function threeRounds(db: Db) {
  await sim('lock', { asset: MACHINE, user: 'AAUSER01' });
  await round(db, '2027-02-15 15:15');
  await sim('unlock', { asset: MACHINE });
  await sim('lose-answer');
  await round(db, '2027-02-15 15:30');
  await round(db, '2027-02-15 15:45');
}

// ---------- the room is typed back in SAP
export async function roomChangedInSap(db: Db) {
  const p = await people(db);
  at('2027-02-25 13:00');
  await reserveTags(db, p['wh.keeper'], { group: 'MC', count: 1, reservedFor: 'รถลากพาเลทไฟฟ้า' });
  await arrives(db, p['wh.keeper'], '2027-02-25 13:30', {
    n: 15, tag: 'TC-MC-0015', name: 'รถลากพาเลทไฟฟ้า', category: 'รถลากพาเลท', serial: 'PT20-2702-007',
    plant: '1100', location: 'WH01', room: null, asset: '200014-0', reason: 'ซื้อเข้า',
  });
  await cancelledOrder(db);
  await morning(db, '2027-03-01');
  await sim('change', { asset: MACHINE, from: '2027-02-15', fields: { room: 'W-01' } });
  await morning(db, '2027-03-02');
}
/** Four numbers for an order that was cancelled. Nobody ever gets them again. */
async function cancelledOrder(db: Db) {
  const p = await people(db), order = 'ใบขอซื้อโต๊ะเชื่อม 4 ตัว';
  at('2027-02-26 09:00');
  const tags = await reserveTags(db, p['acc.asset'], { group: 'MC', count: 4, reservedFor: order });
  at('2027-02-26 16:00');
  for (const tag of tags) await closeTag(db, p['acc.asset'], tag, 'ยกเลิกใบขอซื้อ');
}

/** The keeper goes there, scans the label in W-02 and decides. The booth of the painting line arrives on the same day. */
export async function amsIsRight(db: Db) {
  const p = await people(db);
  const { id } = (await db.one(`select conflict_id as id from ams_conflict where status = 'รอดูของ'`))!;
  at('2027-03-02 09:20');
  await see(db, p['weld.keeper'], id, { place: 'AMS', tag: 'TC-MC-0012' });
  await photo(db, p['weld.keeper'], 12, { kind: SEEN_PHOTO });
  at('2027-03-02 09:30');
  await decide(db, p['weld.keeper'], id, 'AMS');
  await round(db, '2027-03-02 09:45');

  await reserveTags(db, p['acc.asset'], { group: 'MC', count: 2, reservedFor: 'สายพ่นสี' });
  await arrives(db, p['paint.keeper'], '2027-03-02 13:00', {
    n: 20, tag: 'TC-MC-0020', name: 'ห้องพ่นสี', category: 'สายพ่นสี', serial: 'PB09-2702-003', status: 'ยังไม่ส่งมอบ',
    plant: '1000', location: 'PAINT', room: 'PT-01', asset: '400005-0', reason: 'ระหว่างติดตั้ง',
  });
  await morning(db, '2027-03-03');
}
