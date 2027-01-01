// A request as the pages show it: who asked, where the
// items come from and go to, and what this user may do now.
import { WHOLE_PHOTO, type Holding, type RequestView, type RetireNumber, type User } from '../shared/types.ts';
import { has, holds, leads, looksAfter } from './auth.ts';
import { today } from './clock.ts';
import type { Db } from './db.ts';
import { findItems, maySeeMoney, toItem } from './items.ts';
import { everybody, mayDecide, mayReceive, OPEN, type Known, type Row } from './request-rules.ts';
import { nameOf, stepsOf } from './request-steps.ts';

/** The requests this user may see, newest first. A closed one
 *  leaves the list after a year, the item still points to it. */
export async function listRequests(db: Db, user: User, box = 'all'): Promise<RequestView[]> {
  const views = await load(db, user, 'q.status = any($1) or q.requested_on > $2::date - 365', [OPEN, today()]);
  if (box === 'mine') return views.filter(v => v.requestedBy === user.userId);
  if (box === 'approve') return views.filter(v => v.mayApprove);
  if (box === 'receive') return views.filter(v => v.mayConfirm);
  return views;
}
export const readRequest = async (db: Db, user: User, no: string): Promise<RequestView | undefined> =>
  (await load(db, user, 'q.request_no = $1', [no]))[0];

/** Reads everything about the requests with a few statements, not with a few for every request. */
async function load(db: Db, user: User, where: string, params: unknown[]): Promise<RequestView[]> {
  const requests = await db.q(
    `select q.*, array(select x.item_id from ams_request_item x where x.request_no = q.request_no) as item_ids,
            exists (select 1 from ams_request_item x where x.request_no = q.request_no and x.found_again) as found_again
     from ams_request q where ${where} order by requested_on desc, request_no desc`, params);
  const nos = requests.map(q => q.request_no), ids = requests.flatMap(q => q.item_ids);
  const people = await everybody(db);
  const items = await findItems(db, 'i.item_id = any($1)', [ids]);
  // late: a newer move was known when this one was written
  const moves = await db.q(
    `select m.*, exists (select 1 from ams_move n where n.item_id = m.item_id
                                                    and n.moved_on > m.moved_on and n.move_id < m.move_id) as late
     from ams_move m where request_no = any($1)`, [nos]);
  const messages = await db.q('select request_no, status, sent_at from ams_outbox where request_no = any($1)', [nos]);
  const photos = await db.q(`select item_id, max(file_id) as file_id from ams_file
                             where item_id = any($1) and kind = $2 group by item_id`, [ids, WHOLE_PHOTO]);
  for (const i of items) i.photo = photos.find(p => p.item_id === i.item_id)?.file_id ?? null;
  return requests.map(q => {
    const own = (r: Row) => r.request_no === q.request_no;
    const its = items.filter(i => q.item_ids.includes(i.item_id));
    return { q, people, items: its, moves: moves.filter(own), messages: messages.filter(own) };
  }).filter(d => maySee(user, d)).map(d => view(user, d));
}
/** One request with all that belongs to it. */
export interface Dossier { q: Row; items: Row[]; moves: Row[]; messages: Row[]; people: Known[] }

/** People who took part or have to, everybody who looks after
 *  one of the items, and those who see everything anyway. */
const maySee = (u: User, { q, items }: Dossier) =>
  has(u, 'บัญชีสินทรัพย์', 'ผู้ดูแลระบบ AMS', 'ผู้ตรวจสอบ')
  || [q.requested_by, q.approved_by, q.confirmed_by].includes(u.userId) || mayReceive(u, q)
  || items.some(i => looksAfter(u, { plant: i.plant, location: i.location }) || leads(u, i.cost_center)
    || holds(u, { holderNo: i.holder_no }));

function view(user: User, d: Dossier): RequestView {
  const { q } = d, steps = stepsOf(d), waiting = q.status === 'รออนุมัติ', retire = q.type === 'ตัดออก';
  const others = ![q.requested_by, q.approved_by].includes(user.userId);
  return {
    requestNo: q.request_no, type: q.type, status: q.status, reason: q.reason,
    requestedBy: q.requested_by, requestedName: nameOf(d, q.requested_by), requestedOn: q.requested_on, plannedOn: q.planned_on,
    approvedBy: q.approved_by, approvedOn: q.approved_on, confirmedBy: q.confirmed_by, confirmedAt: q.confirmed_at,
    to: { plant: q.to_plant, location: q.to_location, room: q.to_room, holderNo: q.to_holder },
    toHolderName: holderName(d, q.to_holder), movedOn: d.moves[0]?.moved_on ?? null,
    items: d.items.map(i => ({ ...toItem(i, user), from: from(d, i), photo: i.photo })),
    numbers: retire ? retireNumbers(user, d.items, !!q.posted_by) : [],
    posting: retire && q.posted_by ? { sapDocNo: q.sap_doc_no, effectiveOn: q.effective_on } : null,
    today: today(), steps, waitingFor: steps.find(s => s.state === 'now')?.note ?? null,
    mayApprove: waiting && !q.approved_by && mayDecide(user, q.requested_by, d.items),
    mayConfirm: waiting && !!q.approved_by && mayReceive(user, q),
    mayCancel: q.requested_by === user.userId && OPEN.includes(q.status),
    mayPost: retire && q.status === 'รอบัญชี' && !q.found_again && has(user, 'บัญชีสินทรัพย์') && others,
  };
}
const holderName = (d: Dossier, no: string | null) => (no && d.people.find(p => p.employeeNo === no)?.name) || no;

/** Once an item has moved it shows its new place, so the old one has to come from the history. */
function from(d: Dossier, i: Row): Holding {
  const m = d.moves.find(m => m.item_id === i.item_id);
  const at = m ? { plant: m.from_plant, location: m.from_location, room: m.from_room, holderNo: m.from_holder }
    : { plant: i.plant, location: i.location, room: i.room, holderNo: i.holder_no };
  return { ...at, holderName: holderName(d, at.holderNo) };
}
/** Five chairs of fifty share one SAP number, so accounting has to know how many of them go.
 *  Once it is posted, quantity and costs in SAP are those of the rest, so they are left out. */
function retireNumbers(user: User, items: Row[], posted: boolean): RetireNumber[] {
  const numbers = new Map<string, RetireNumber>();
  for (const i of items.filter(i => i.asset_no)) {
    const key = `${i.asset_no}-${i.sub_no}`, money = i.apc != null && !posted && maySeeMoney(i, user) ? { apc: i.apc } : {};
    const n = numbers.get(key)
      ?? { assetNo: i.asset_no, subNo: i.sub_no, items: 0, quantity: posted ? null : i.quantity, ...money };
    numbers.set(key, { ...n, items: n.items + 1 });
  }
  return [...numbers.values()];
}
