// The open conflicts a user may see, as questions. What was closed
// in the last month stays, so that people see how it ended.
import { agree } from '../shared/sap.ts';
import { SEEN_PHOTO, type ConflictAbout, type ConflictCase, type User } from '../shared/types.ts';
import { sight } from './auth.ts';
import { now } from './clock.ts';
import { ABOUT, aboutOf, maySettle, valueOf, wasSeen, type Side } from './conflict-steps.ts';
import type { Db } from './db.ts';
import { findItems } from './items.ts';

type Row = Record<string, any>;
const CLOSED = 'ปิดแล้ว', MONTH = 30 * 24 * 3600_000;
const nameOf = (column: string) => `coalesce((select name from ams_user where user_id = ${column}), ${column})`;

/** One row for each field, with what the page tells about it:
 *  since when, who looked, what SAP said before, which photos. */
const conflicts = (db: Db) => db.q(
  `select c.*, ${nameOf('seen_by')} as seen_name, ${nameOf('decided_by')} as decided_name, moved_on, request_no,
          (select old_value from ams_sap_event e join ams_sync_log r using (run_id)
             join ams_sap_link l on (l.company_code, l.asset_no, l.sub_no) = (e.company_code, e.asset_no, e.sub_no)
           where l.item_id = c.item_id and r.started_at = c.found_at and e.field = c.field limit 1) as sap_before,
          (select status from ams_outbox o where o.conflict_id = c.conflict_id and c.decision is not null
           order by message_id desc limit 1) as sending,
          array(select file_id from ams_file f
                where f.item_id = c.item_id and kind = $1 and added_at >= c.found_at order by file_id) as photos
   from ams_conflict c left join lateral (
     select moved_on, request_no from ams_move m
     where m.item_id = c.item_id and case c.field
       when 'holder_no' then from_holder is distinct from to_holder
       else (from_plant, from_location, from_room) is distinct from (to_plant, to_location, to_room) end
     order by moved_on desc, move_id desc limit 1) m on c.field in ('location', 'room', 'holder_no')
   where status <> '${CLOSED}' or found_at > $2 order by conflict_id`,
  [SEEN_PHOTO, new Date(now().getTime() - MONTH).toISOString()]);

export async function conflictCases(db: Db, user: User): Promise<ConflictCase[]> {
  const cases = new Map<string, Row[]>();              // location and room of one item belong together
  for (const c of await conflicts(db)) {
    const key = [c.item_id, aboutOf(c.field), c.status === CLOSED ? c.found_at : c.decision].join();
    cases.set(key, [...cases.get(key) ?? [], c]);
  }
  const items = await findItems(db, 'i.item_id = any($1)', [[...cases.values()].map(rows => rows[0].item_id)]);
  const itemOf = new Map(items.map(i => [i.item_id, i]));
  return [...cases.values()]
    .filter(([c]) => sees(user, aboutOf(c.field), itemOf.get(c.item_id)!))
    .map(rows => toCase(user, rows, itemOf.get(rows[0].item_id)!))
    .sort((a, b) => Number(waits(b)) - Number(waits(a)) || b.foundAt.localeCompare(a.foundAt));
}
const sees = (u: User, about: string, i: Row) => maySettle(u, about, i)
  || sight(u, { plant: i.plant, location: i.location, holderNo: i.holder_no }, i.cost_center) === 'full';
const waits = (c: ConflictCase) => c.mine && !c.decision && c.status !== CLOSED;

const inWords = (values: (string | null)[]) => values.filter(Boolean).join(' / ') || null;
function toCase(user: User, rows: Row[], item: Row): ConflictCase {
  const [c] = rows, about = aboutOf(c.field) as ConflictAbout, closed = c.status === CLOSED;
  const fits = wasSeen(item, rows, 'AMS') ? 'AMS' : wasSeen(item, rows, 'SAP') ? 'SAP' : null;
  const value = (side: Side) => inWords(closed ? rows.map(r => side === 'AMS' ? r.ams_value : r.sap_value)
    : ABOUT[about].map(f => valueOf(item, side, f)));
  return {
    conflictId: c.conflict_id, about, itemId: item.item_id, itemName: item.name, tagNo: item.tag_no,
    asset: item.asset_no && { companyCode: item.company_code, assetNo: item.asset_no, subNo: item.sub_no },
    ams: value('AMS'), amsSince: c.moved_on, requestNo: c.request_no,
    sap: value('SAP'), sapBefore: inWords(rows.map(r => r.sap_before)), readAt: item.read_at,
    foundAt: c.found_at, status: c.status, decision: c.decision, decidedBy: c.decided_name,
    // when only the room differs, only the room was written down. People read the whole place
    seen: c.seen_at && {
      value: fits && !closed ? value(fits) : inWords(rows.map(r => r.seen_value)), by: c.seen_name, at: c.seen_at,
    },
    fits, photos: c.photos,
    sending: rows.map(r => r.sending).find(Boolean) ?? null,
    equal: !closed && rows.every(r => agree(r.field, valueOf(item, 'AMS', r.field), valueOf(item, 'SAP', r.field))),
    who: about === 'ผู้ถือครอง' ? 'หัวหน้าแผนก' : `ผู้ดูแลพื้นที่ ${item.location ?? item.plant}`,
    mine: !!maySettle(user, about, item),
  };
}
