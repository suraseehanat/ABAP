// One item has moved or changed hands: history, current place and the message for SAP belong together.
import type { User } from '../shared/types.ts';
import { now } from './clock.ts';
import type { Db } from './db.ts';
import { changeItem } from './items.ts';
import { enqueue } from './outbox.ts';
import type { Row } from './request-rules.ts';

const PLACE = ['plant', 'location', 'room', 'holder_no'] as const;

export const isNewest = (item: Row, movedOn: string) => !item.last_move || movedOn >= item.last_move;

/** When a newer move is known already, only the history grows: the item stays where it is, and
 *  accounting puts the period into SAP by hand, because a message would end the newer period there. */
export async function recordMove(db: Db, user: User, r: Row, item: Row, movedOn: string) {
  const newest = isNewest(item, movedOn), from = newest ? item : await placeOn(db, item, movedOn);
  const to: Row = {
    plant: from.plant,
    location: r.to_location ?? from.location,
    // a new location without a room has no room, not the old one
    room: r.to_location ? r.to_room : from.room,
    holder_no: r.type === 'ส่งมอบ' ? r.to_holder : from.holder_no,
  };
  const accepted = r.type === 'ส่งมอบ' && item.status === 'ยังไม่ส่งมอบ';
  // It is there already: somebody has decided in the meantime that SAP is right (conflict-steps.ts)
  if (!accepted && PLACE.every(f => from[f] === to[f])) return;
  await db.q(
    `insert into ams_move (item_id, from_plant, from_location, from_room, from_holder,
                           to_plant, to_location, to_room, to_holder, moved_on, recorded_at, request_no)
     values ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12)`,
    [item.item_id, ...PLACE.map(f => from[f]), ...PLACE.map(f => to[f]), movedOn, now().toISOString(), r.request_no]);
  if (!newest) return;

  if (accepted) Object.assign(to, { status: 'พร้อมใช้', ready_on: movedOn });
  await changeItem(db, item.item_id, to, user.userId);
  const payload = forSap(from, to), message = { itemId: item.item_id, effectiveOn: movedOn, requestNo: r.request_no, payload };
  if ('location' in payload) await forgetSighting(db, item.item_id);
  if (Object.keys(payload).length) await enqueue(db, { kind: 'ย้ายและส่งมอบ', ...message });
}
/** Somebody has looked where the item stands, because AMS and SAP disagree. Now it stands somewhere else. */
const forgetSighting = (db: Db, itemId: string) => db.q(
  `update ams_conflict set status = 'รอดูของ', seen_value = null, seen_by = null, seen_at = null
   where item_id = $1 and field in ('location', 'room') and status <> 'ปิดแล้ว' and decision is null`, [itemId]);
/** Only what changed. The room always travels with its
 *  location, an empty room has to be emptied in SAP as well. */
const forSap = (from: Row, to: Row): Record<string, string | null> => ({
  ...(from.location !== to.location || from.room !== to.room ? { location: to.location, room: to.room } : {}),
  ...(from.holder_no !== to.holder_no ? { holder_no: to.holder_no } : {}),
});
/** Where the item was on a day in the past, read from the
 *  history. Before its first line it was simply not here. */
async function placeOn(db: Db, item: Row, day: string): Promise<Row> {
  const m = await db.one(
    `select to_plant as plant, to_location as location, to_room as room, to_holder as holder_no from ams_move
     where item_id = $1 and moved_on <= $2 order by moved_on desc, move_id desc limit 1`, [item.item_id, day]);
  return m ?? { plant: item.plant, location: null, room: null, holder_no: null };
}
