// Who may ask, decide and receive, and what stands in the way.
// The pages and the steps of a request use the same rules.
import { UNDER_CONSTRUCTION } from '../shared/sap.ts';
import type { Asking, Item, User } from '../shared/types.ts';
import { holds, leads, looksAfter } from './auth.ts';
import { today } from './clock.ts';
import type { Db } from './db.ts';
import { findItems } from './items.ts';

export type Row = Record<string, any>;
export const OPEN = ['ร่าง', 'รออนุมัติ', 'รอบัญชี'];
/** A move that is approved keeps the status รออนุมัติ until the thing has arrived. For a reader that
 *  is wrong, so the pages say รอรับของ. For a select list of ams_request (web/pages/requests/words.ts). */
export const SHOWN_STATUS = `case when status = 'รออนุมัติ' and approved_by is not null then 'รอรับของ' else status end`;

const MAY_ASK: Record<Asking, (u: User, i: Pick<Item, 'plant' | 'location' | 'holderNo'>) => boolean> = {
  'ย้ายที่': looksAfter,
  // the keeper steps in when somebody has left the company
  'ส่งมอบ': (u, i) => looksAfter(u, i) || holds(u, i),
  'ตัดออก': looksAfter,
};
export const ASKINGS = Object.keys(MAY_ASK) as Asking[];

/** Items with the facts that can stop a request: an open
 *  request, a running count, the day of the last move. */
export async function askRows(db: Db, where: string, params: unknown[]): Promise<Row[]> {
  const rows = await findItems(db, where, params);
  const facts = await db.q(
    `select i.item_id, (select max(moved_on) from ams_move m where m.item_id = i.item_id) as last_move,
            (select max(q.request_no) from ams_request_item x join ams_request q using (request_no)
             where x.item_id = i.item_id and q.status = any($2)) as open_request,
            exists (select 1 from ams_count_expected e join ams_count_round c using (round_no)
                    where e.item_id = i.item_id and c.status = 'กำลังนับ') as counting
     from ams_item i where i.item_id = any($1)`, [rows.map(r => r.item_id), OPEN]);
  const of = new Map(facts.map(f => [f.item_id, f]));
  return rows.map(r => ({ ...r, ...of.get(r.item_id) }));
}

/** Why this item cannot be moved now, as a message code. Asked
 *  when the request is made and again when the item arrives. */
export function cannotMove(r: Row): string | undefined {
  if (['รอตัดออก', 'ตัดออกแล้ว'].includes(r.status)) return 'request_item_retired';
  if (r.status === 'หาไม่เจอ') return 'request_item_lost';
  if (r.counting) return 'request_item_counting';
}
/** Why this user cannot ask this for the item now. Nothing = go ahead. */
export function obstacle(user: User, type: Asking, r: Row): string | undefined {
  if (!MAY_ASK[type](user, { plant: r.plant, location: r.location, holderNo: r.holder_no })) return 'request_item_not_yours';
  if (r.open_request) return 'request_item_busy';
  // what is lost cannot be moved, but it can be written off
  if (type === 'ตัดออก' && r.status === 'หาไม่เจอ') return;
  return cannotMove(r) ?? unfinished(type, r);
}
// what is still being built has no value of its own yet,
// accounting has to clear the construction number first
const unfinished = (type: Asking, r: Row) =>
  type === 'ตัดออก' && r.status === 'ยังไม่ส่งมอบ' && r.asset_class === UNDER_CONSTRUCTION
    ? 'request_item_unfinished' : undefined;

/** Everybody AMS knows, with the roles of today. People who left keep their name but can do nothing. */
export type Known = User & { active: boolean };
export const everybody = (db: Db) => db.q<Known>(
  `select u.user_id as "userId", u.name, u.employee_no as "employeeNo", u.active,
          coalesce(json_agg(r) filter (where r.role is not null), '[]') as roles
   from ams_user u left join ams_user_role r on r.user_id = u.user_id and u.active
                                            and r.valid_from <= $1 and (r.valid_to is null or r.valid_to >= $1)
   group by u.user_id order by u.user_id`, [today()]);

/** A head decides for the cost centers he leads, and never on his own request. */
export const mayDecide = (u: User, requestedBy: string, items: Row[]) =>
  u.userId !== requestedBy && items.every(i => leads(u, i.cost_center));
/** The new holder confirms in person. When nobody holds the
 *  item afterwards, the keeper of the destination does. */
export const mayReceive = (u: User, request: Row) =>
  request.type !== 'ตัดออก' && (request.to_holder ? u.employeeNo === request.to_holder
    : looksAfter(u, { plant: request.to_plant, location: request.to_location }));
