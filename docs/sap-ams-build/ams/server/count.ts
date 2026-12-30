// A round goes forward only: เตรียม, กำลังนับ, ตามของ, ปิดแล้ว. Each step locks the round, checks who asks and writes
// everything it changes in one transaction.
import { roomMatters } from '../shared/count.ts';
import type { FinishAnswer, RoundMissing, RoundStatus, User } from '../shared/types.ts';
import { has } from './auth.ts';
import { now } from './clock.ts';
import { followList } from './count-follow.ts';
import { areaOf, lockRound, type Row } from './count-lines.ts';
import { countDates } from './count-lists.ts';
import { headsOf, maySign } from './count-people.ts';
import { phonesAtWork, writePhone } from './count-phone.ts';
import { roundView } from './count-view.ts';
import { audit, type Db } from './db.ts';
import { need } from './http.ts';
import { changeItem } from './items.ts';
import { enqueue } from './outbox.ts';

export { addLines } from './count-lines.ts';
export { openRound } from './count-open.ts';
export { roundView } from './count-view.ts';

const RETIRED = 'ตัดออกแล้ว';

async function moveOn(db: Db, no: string, from: RoundStatus, to: RoundStatus, user: User) {
  await db.q('update ams_count_round set status = $2 where round_no = $1', [no, to]);
  await audit(db, 'ams_count_round', no, 'status', from, to, user.userId, now());
}

/** Locks the list: a copy of every item of the plant as AMS knows it now. Whoever changes a place later does not change
 *  what the counters compare with. */
export const startRound = (db: Db, user: User, no: string) => db.tx(async t => {
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  const round = await lockRound(t, no, 'เตรียม');
  const items = await itemsToCount(t, round.plant);
  const nowhere = items.filter(i => !round.areas.some((a: Row) => a.location === i.location));
  need(items.length, 409, 'nothing_to_count');
  // nobody would look for an item outside the areas, and it would end as หาไม่เจอ
  need(!nowhere.length, 409, 'items_without_area', nowhere.map(i => `${i.name} (${i.location ?? 'ไม่มีที่ตั้ง'})`));
  for (const i of items) {
    await t.q(
      `insert into ams_count_expected (round_no, item_id, location, room, holder_no, item_status, room_matters)
       values ($1, $2, $3, $4, $5, $6, $7)`,
      [no, i.item_id, i.location, i.room, i.holder_no, i.status, roomMatters(i.room, i.same_number)]);
  }
  await t.q('update ams_count_round set locked_at = $2 where round_no = $1', [no, now().toISOString()]);
  await moveOn(t, no, 'เตรียม', 'กำลังนับ', user);
});

/** Built from the items of AMS, not from SAP: SAP does not know single chairs, nor what arrived before accounting knew. */
const itemsToCount = (db: Db, plant: string) => db.q(
  `select i.*, (select count(*) from ams_sap_link own join ams_sap_link x using (company_code, asset_no, sub_no)
                where own.item_id = i.item_id and own.valid_to is null and x.valid_to is null) as same_number
   from ams_item i
   where i.plant = $1 and i.status <> $2 and coalesce(i.tag_no, '') not like 'TC-BD-%' order by i.item_id`, [plant, RETIRED]);

/** "I am done here." The area is finished when no other phone is still at work in it. Accounting may finish without
 *  waiting, for the day a phone is lost; lines that turn up later still count. */
export const finishArea = (
  db: Db, user: User, no: string, location: string, phoneId?: string,
): Promise<FinishAnswer> => db.tx(async t => {
  const round = await lockRound(t, no, 'กำลังนับ', 'ตามของ');
  const area = areaOf(round, location);
  const counter = area.counter.includes(user.userId);
  need(counter || has(user, 'บัญชีสินทรัพย์'), 403, 'not_counter');
  if (area.finished_at) return { finished: true, waitingFor: [] };       // pressed twice, or the answer got lost
  if (counter && phoneId) await writePhone(t, user, no, { phoneId, location, waiting: 0, done: true });
  const atWork = await phonesAtWork(t, no, location);
  if (counter && atWork.length) return { finished: false, waitingFor: atWork };

  await t.q('update ams_count_area set finished_at = $3, finished_by = $4 where (round_no, location) = ($1, $2)',
    [no, location, now().toISOString(), user.userId]);
  if (round.areas.every((a: Row) => a.finished_at || a.location === location)) await recordMissing(t, no, user);
  return { finished: true, waitingFor: [] };
});

/** Only when the last area is finished "not scanned yet" becomes หาไม่เจอ: until then the item may stand in another area.
 *  The line carries the name of the person who finished the area where the item should be. */
async function recordMissing(db: Db, no: string, user: User) {
  const missing = await db.q(
    `select e.item_id, a.finished_by, i.status
     from ams_count_expected e join ams_count_area a using (round_no, location) join ams_item i using (item_id)
     where e.round_no = $1 and not exists
       (select 1 from ams_count_line l where (l.round_no, l.item_id) = (e.round_no, e.item_id)) order by e.item_id`, [no]);
  for (const m of missing) {
    await db.q(
      `insert into ams_count_line (line_id, round_no, item_id, result, counted_by, counted_at, received_at)
       values (gen_random_uuid(), $1, $2, 'หาไม่เจอ', $3, $4, $4)`, [no, m.item_id, m.finished_by, now().toISOString()]);
    const leaving = ['รอตัดออก', RETIRED].includes(m.status);            // already on its way out: that says more
    if (!leaving) await changeItem(db, m.item_id, { status: 'หาไม่เจอ' }, m.finished_by);
  }
  await moveOn(db, no, 'กำลังนับ', 'ตามของ', user);
}

/** The head of the department accepts the result of an area, once nothing in it is open any more. */
export const signArea = (db: Db, user: User, no: string, location: string) => db.tx(async t => {
  const round = await lockRound(t, no, 'ตามของ');
  const area = areaOf(round, location);
  need(maySign(user, (await headsOf(t, no)).get(location)?.costCenter), 403, 'not_your_area_to_sign');
  if (area.signed_by) return;
  const open = (await followList(t, round)).filter(f => !f.answer && (f.want ?? f.found).location === location);
  need(!open.length, 409, 'area_open', open.map(f => f.name));
  await t.q('update ams_count_area set signed_by = $3, signed_at = $4 where (round_no, location) = ($1, $2)',
    [no, location, user.userId, now().toISOString()]);
  await audit(t, 'ams_count_area', `${no} ${location}`, 'signed_by', null, user.userId, user.userId, now());
});

const settled = (m: RoundMissing) => !m.noResult && !m.open && !m.unsigned.length;

/** Closes the round for good. Then, and only then, SAP hears when each number was last seen. */
export const closeRound = (db: Db, user: User, no: string) => db.tx(async t => {
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  await lockRound(t, no, 'ตามของ');
  const { missing } = await roundView(t, no);
  need(settled(missing), 409, 'round_not_ready', missing);
  await t.q('update ams_count_round set closed_at = $2 where round_no = $1', [no, now().toISOString()]);
  await moveOn(t, no, 'ตามของ', 'ปิดแล้ว', user);
  for (const { itemId, day } of await countDates(t, no)) {
    if (day) await enqueue(t, { kind: 'ผลตรวจนับ', itemId, effectiveOn: day, payload: { counted_on: day, count_note: no } });
  }
});
