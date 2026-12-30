// What a line of the count changes besides itself: the status
// of the item, a request to write it off, a signature.
import type { User } from '../shared/types.ts';
import { now } from './clock.ts';
import type { Row } from './count-lines.ts';
import { audit, type Db } from './db.ts';
import { changeItem } from './items.ts';

/** An item that was missing gets back the status it had at the lock, for example
 *  ให้ยืม. When it is already approved as lost, the request keeps that status
 *  until somebody withdraws it, and accounting cannot post it any more. */
export async function foundAgain(db: Db, item: Row, locked: string, user: User) {
  const back = ['หาไม่เจอ', 'รอตัดออก'].includes(locked) ? 'พร้อมใช้' : locked;
  if (item.status === 'หาไม่เจอ') await changeItem(db, item.item_id, { status: back }, user.userId);
  if (item.status === 'รอตัดออก') await db.q(
    `update ams_request_item x set found_again = true, prev_item_status = $2 from ams_request q
     where q.request_no = x.request_no and q.status = 'รอบัญชี' and x.item_id = $1 and x.prev_item_status = 'หาไม่เจอ'`,
    [item.item_id, back]);
}

/** Everything on the list that nobody has seen. The line carries the
 *  name of the person who finished the area where the item should be. */
export async function recordMissing(db: Db, round: Row, user: User) {
  const missing = await db.q(
    `select e.item_id, e.location, a.finished_by, i.status
     from ams_count_expected e join ams_count_area a using (round_no, location) join ams_item i using (item_id)
     where e.round_no = $1 and e.item_id not in
       (select item_id from ams_count_last where round_no = $1 and item_id is not null) order by e.item_id`,
    [round.round_no]);
  for (const m of missing) {
    await db.q(
      `insert into ams_count_line (line_id, round_no, item_id, result, counted_by, counted_at, received_at)
       values (gen_random_uuid(), $1, $2, 'หาไม่เจอ', $3, $4, $4)`,
      [round.round_no, m.item_id, m.finished_by, now().toISOString()]);
    // already on its way out: that says more
    const leaving = ['รอตัดออก', 'ตัดออกแล้ว'].includes(m.status);
    if (!leaving) await changeItem(db, m.item_id, { status: 'หาไม่เจอ' }, m.finished_by);
    await takeSignatureOff(db, round, m.location, user);
  }
}

/** A signature stands for the result the head has seen. A
 *  new line takes it off, and the head signs once more. */
export async function takeSignatureOff(db: Db, round: Row, location: string, user: User) {
  const area = round.areas.find((a: Row) => a.location === location);
  if (!area?.signed_by) return;
  await db.q('update ams_count_area set signed_by = null, signed_at = null where (round_no, location) = ($1, $2)',
    [round.round_no, location]);
  await audit(db, 'ams_count_area', `${round.round_no} ${location}`, 'signed_by', area.signed_by, null, user.userId, now());
  area.signed_by = null;
}
