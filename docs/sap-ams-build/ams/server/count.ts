// A round goes forward only: เตรียม, กำลังนับ, ตามของ, ปิดแล้ว. Each step locks the
// round, checks who asks and writes everything it changes in one transaction.
import { isBuilding, roomMatters } from '../shared/count.ts';
import type {
  CountFollow, FinishAnswer, PhoneReport, RoundMissing, RoundStatus, User,
} from '../shared/types.ts';
import { has } from './auth.ts';
import { now } from './clock.ts';
import { recordMissing } from './count-effects.ts';
import { followList } from './count-follow.ts';
import { areaOf, isId, lockRound, type Row } from './count-lines.ts';
import { countDates, seenDates } from './count-lists.ts';
import { headsOf, maySign } from './count-people.ts';
import { neverHeardFrom, phonesAtWork, writePhone } from './count-phone.ts';
import { roundView } from './count-view.ts';
import { audit, type Db } from './db.ts';
import { need } from './http.ts';
import { enqueue } from './outbox.ts';

export { addLines } from './count-lines.ts';
export { changeCounters, deleteRound, openRound } from './count-open.ts';
export { roundView } from './count-view.ts';

async function moveOn(db: Db, no: string, from: RoundStatus, to: RoundStatus, user: User) {
  await db.q('update ams_count_round set status = $2 where round_no = $1', [no, to]);
  await audit(db, 'ams_count_round', no, 'status', from, to, user.userId, now());
}

/** Locks the list: a copy of every item of the plant as AMS knows it now. Whoever
 *  changes a place later does not change what the counters compare with. */
export const startRound = (db: Db, user: User, no: string) => db.tx(async t => {
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  const round = await lockRound(t, no, 'เตรียม');
  const items = await itemsToCount(t, round.plant);
  const nowhere = items.filter(i => !round.areas.some((a: Row) => a.location === i.location));
  need(items.length, 409, 'nothing_to_count');
  // nobody would look for an item outside the areas, so it would never
  // get a line, not even หาไม่เจอ, and the round could not be closed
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

/** Built from the items of AMS, not from SAP: SAP does not know
 *  single chairs, nor what arrived before accounting knew. */
async function itemsToCount(db: Db, plant: string): Promise<Row[]> {
  const items = await db.q(
    `select i.*, (select count(*) from ams_sap_link own join ams_sap_link x using (company_code, asset_no, sub_no)
                  where own.item_id = i.item_id and own.valid_to is null and x.valid_to is null) as same_number
     from ams_item i where i.plant = $1 and i.status <> 'ตัดออกแล้ว' order by i.item_id`, [plant]);
  return items.filter(i => !isBuilding(i.tag_no));
}

/** "I am done here." The area is finished when no other phone is still at
 *  work in it. Accounting may finish without waiting, for the day a phone is
 *  lost; lines that turn up later still count until the round is closed. */
export const finishArea = (
  db: Db, user: User, no: string, location: string, phoneId?: string,
): Promise<FinishAnswer> => db.tx(async t => {
  const round = await lockRound(t, no, 'กำลังนับ', 'ตามของ');
  const area = areaOf(round, location);
  const counter = area.counter.includes(user.userId);
  need(counter || has(user, 'บัญชีสินทรัพย์'), 403, 'not_counter');
  if (counter && phoneId) await writePhone(t, user, no, { phoneId, location, waiting: 0, done: true });
  const unheard = await neverHeardFrom(t, no, location, user);
  // pressed twice, or accounting has finished the area already
  if (area.finished_at) return { finished: true, waitingFor: [], unheard };
  const waitingFor = (await phonesAtWork(t, no)).filter(p => p.location === location);
  if (counter && waitingFor.length) return { finished: false, waitingFor, unheard };

  await endArea(t, round, location, user);
  return { finished: true, waitingFor: [], unheard };
});

/** A phone tells what it still holds for an area. The server cannot know about lines in a hall
 *  without signal. When everybody has pressed and only this was missing, the area ends here. */
export const reportPhone = (
  db: Db, user: User, no: string, p: PhoneReport,
): Promise<{ finished: boolean }> => db.tx(async t => {
  const round = await lockRound(t, no, 'กำลังนับ', 'ตามของ'), area = areaOf(round, p.location);
  need(isId(p.phoneId) && Number.isInteger(p.waiting) && p.waiting >= 0, 400, 'line_bad');
  // a keeper who looks again holds up nobody
  const counter = area.counter.includes(user.userId);
  if (counter) await writePhone(t, user, no, p);
  if (area.finished_at || !counter || !p.done) return { finished: !!area.finished_at };
  const somebody = (await phonesAtWork(t, no)).some(w => w.location === p.location);
  if (!somebody) await endArea(t, round, p.location, user);
  return { finished: !somebody };
});

async function endArea(t: Db, round: Row, location: string, user: User) {
  await t.q(
    `update ams_count_area set finished_at = $3, finished_by = $4
     where (round_no, location) = ($1, $2)`, [round.round_no, location, now().toISOString(), user.userId]);
  if (round.areas.every((a: Row) => a.finished_at || a.location === location)) await finishCounting(t, round, user);
}
/** Only when the last area is finished "not scanned yet" becomes
 *  หาไม่เจอ: until then the item may stand in another area. */
async function finishCounting(db: Db, round: Row, user: User) {
  await recordMissing(db, round, user);
  await moveOn(db, round.round_no, 'กำลังนับ', 'ตามของ', user);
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

/** Closes the round for good. Then, and only then, SAP hears when each number was last seen. withoutPhones:
 *  accounting knows which phones may still hold lines, and that nobody takes those lines any more. */
export const closeRound = (db: Db, user: User, no: string, withoutPhones = false) => db.tx(async t => {
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  await lockRound(t, no, 'ตามของ');
  const { missing, follow } = await roundView(t, no);
  need(settled(missing), 409, 'round_not_ready', missing);
  need(withoutPhones || !missing.phones.length, 409, 'round_phones', missing.phones);
  await t.q('update ams_count_round set closed_at = $2 where round_no = $1', [no, now().toISOString()]);
  await moveOn(t, no, 'ตามของ', 'ปิดแล้ว', user);
  await keepAnswers(t, no, follow);
  for (const { itemId, day } of await countDates(t, no)) {
    if (day) await enqueue(t, { kind: 'ผลตรวจนับ', itemId, effectiveOn: day, payload: { counted_on: day, count_note: no } });
  }
});
/** Requests can still be withdrawn and numbers retired after this day.
 *  In a closed round nobody could give another answer. */
const keepAnswers = async (db: Db, no: string, follow: CountFollow[]) => db.q(
  'update ams_count_round set closed_follow = $2, closed_dates = $3 where round_no = $1',
  [no, JSON.stringify(follow), JSON.stringify(await seenDates(db, no))]);
