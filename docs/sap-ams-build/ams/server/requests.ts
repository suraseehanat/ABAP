// The life of a request: asked, decided, received or posted. Every step locks the request, checks who
// acts and what the request looks like now, and writes everything that changes in one transaction.
import { isDay } from '../shared/day.ts';
import { RETIRE_CAUSES, type NewRequest, type User } from '../shared/types.ts';
import { has } from './auth.ts';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';
import { AppError, need } from './http.ts';
import { changeItem } from './items.ts';
import { ASKINGS, askRows, cannotMove, everybody, mayDecide, mayReceive, obstacle, type Row } from './request-rules.ts';
import { isNewest, recordMove } from './request-move.ts';

export const createRequest = (db: Db, user: User, n: NewRequest): Promise<string> => db.tx(async t => {
  const reason = n.reason.trim(), ids = [...new Set(n.itemIds)];
  need(ASKINGS.includes(n.type) && ids.length, 422, 'request_incomplete');
  need(reason && reason.length <= 200, 422, 'request_reason');
  need(n.type !== 'ตัดออก' || RETIRE_CAUSES.includes(reason.split(' ')[0]), 422, 'request_cause');
  need(!n.plannedOn || isDay(n.plannedOn), 422, 'request_bad_day');

  // two people may ask for the same item in the same second:
  // the second one waits here and then finds the first request
  await t.q('select 1 from ams_item where item_id = any($1) order by item_id for update', [ids]);
  const items = await askRows(t, 'i.item_id = any($1)', [ids]);
  need(items.length === ids.length, 404, 'item_not_found');
  for (const i of items) {
    const code = obstacle(user, n.type, i);
    if (code) throw new AppError(409, code, { itemId: i.item_id, requestNo: i.open_request });
  }
  const to = await destination(t, n, items);
  await somebodyCanFinish(t, user, { type: n.type, ...to }, items);

  const { no } = (await t.one(`select nextval('ams_request_no') as no`))!;
  const requestNo = `RQ-${today().slice(0, 4)}-${String(no).padStart(4, '0')}`;
  await t.q(
    `insert into ams_request (request_no, type, status, reason, to_plant, to_location, to_room, to_holder,
                              requested_by, requested_on, planned_on)
     values ($1, $2, 'รออนุมัติ', $3, $4, $5, $6, $7, $8, $9, $10)`,
    [requestNo, n.type, reason, to.to_plant, to.to_location, to.to_room, to.to_holder,
     user.userId, today(), n.plannedOn || null]);
  for (const id of ids) await t.q('insert into ams_request_item (request_no, item_id) values ($1, $2)', [requestNo, id]);
  return requestNo;
});

/** Where the items shall go. Without a location they stay where they are and only change hands. */
async function destination(db: Db, n: NewRequest, items: Row[]) {
  if (n.type === 'ตัดออก') return { to_plant: null, to_location: null, to_room: null, to_holder: null };
  const plant = items[0].plant, { location = null, room = null } = n.to ?? {};
  const holderNo = n.type === 'ส่งมอบ' ? n.to?.holderNo ?? null : null;
  need(items.every(i => i.plant === (n.to?.plant ?? plant)), 422, 'request_other_plant');
  need(location || holderNo, 422, 'request_no_destination');
  const rooms = await roomsOf(db, plant, location);
  need(rooms && (!room || rooms.includes(room)), 422, 'request_place_unknown');
  // a handover gives the item to somebody else, or a new machine to its area. Whoever only
  // wants another place for it has to ask for ย้ายที่, or the area there would never be asked
  const changes = (i: Row) => n.type === 'ส่งมอบ' ? i.holder_no !== holderNo || i.status === 'ยังไม่ส่งมอบ'
    : i.location !== location || i.room !== room;
  need(items.every(changes), 422, 'request_nothing_changes');
  // a move must not take the room away in silence: whoever wants none says so with null
  need(n.to?.room !== undefined || !rooms!.length, 422, 'request_room');
  return { to_plant: plant, to_location: location, to_room: room, to_holder: holderNo };
}
/** undefined: this location is not in use. */
async function roomsOf(
  db: Db, plant: string, location: string | null,
): Promise<string[] | undefined> {
  if (!location) return [];
  const place = await db.one(
    `select array(select r.room from ams_room r where (r.plant, r.location) = (l.plant, l.location)) as rooms
     from ams_ref_location l where (l.plant, l.location) = ($1, $2) and l.status = 'ใช้อยู่'`, [plant, location]);
  return place?.rooms;
}
/** A request nobody can approve or receive would wait for ever, so it is not accepted. */
async function somebodyCanFinish(db: Db, user: User, to: Row, items: Row[]) {
  const people = (await everybody(db)).filter(p => p.active);
  if (!people.some(p => mayDecide(p, user.userId, items))) {
    // the cost center comes with the first reading of the SAP number, and it says who decides
    const unknown = items.find(i => !i.cost_center);
    need(!unknown, 409, 'request_no_cost_center', { itemId: unknown?.item_id });
    throw new AppError(409, 'request_no_approver');
  }
  if (to.type === 'ตัดออก') return;
  need(people.some(p => mayReceive(p, to)), 409, to.to_holder ? 'request_holder_unknown' : 'request_no_receiver');
}

/** The request and its items, locked until the end of the transaction: of two people
 *  who press at once the second sees what the first did. Items are always locked in
 *  the order of their numbers, or two requests could wait for each other. */
async function lock(db: Db, no: string) {
  const r = await db.one('select * from ams_request where request_no = $1 for update', [no]);
  if (!r) throw new AppError(404, 'request_unknown');
  const its = 'i.item_id in (select item_id from ams_request_item where request_no = $1)';
  await db.q(`select 1 from ams_item i where ${its} order by item_id for update`, [no]);
  return { r, items: await askRows(db, its, [no]) };
}
const changed = (ok: unknown) => need(ok, 409, 'request_changed');

export const approve = (db: Db, user: User, no: string) => db.tx(async t => {
  const { r, items } = await lock(t, no);
  if (r.approved_by === user.userId) return;         // pressed twice
  checkDecision(user, r, items);
  const retire = r.type === 'ตัดออก';
  await t.q('update ams_request set approved_by = $2, approved_on = $3, status = $4 where request_no = $1',
    [no, user.userId, today(), retire ? 'รอบัญชี' : 'รออนุมัติ']);     // a move stays รออนุมัติ until it has arrived
  if (retire) for (const i of items) {
    await t.q('update ams_request_item set prev_item_status = $3 where (request_no, item_id) = ($1, $2)',
      [no, i.item_id, i.status]);
    await changeItem(t, i.item_id, { status: 'รอตัดออก' }, user.userId);
  }
});
function checkDecision(user: User, r: Row, items: Row[]) {
  need(r.requested_by !== user.userId, 403, 'request_own');
  need(mayDecide(user, r.requested_by, items), 403, 'request_not_your_department');
  changed(r.status === 'รออนุมัติ' && !r.approved_by);
}

const close = (db: Db, no: string, status: string, user: User, reason: string | null) =>
  db.q('update ams_request set status = $2, closed_by = $3, closed_at = $4, closed_reason = $5 where request_no = $1',
    [no, status, user.userId, now().toISOString(), reason]);

export const reject = (db: Db, user: User, no: string, reason: string) => db.tx(async t => {
  const { r, items } = await lock(t, no);
  if (r.status === 'ไม่อนุมัติ' && r.closed_by === user.userId) return;
  checkDecision(user, r, items);
  need(reason.trim() && reason.length <= 200, 422, 'request_reason');
  await close(t, no, 'ไม่อนุมัติ', user, reason.trim());
});

/** Only the person who asked can withdraw, until the item has arrived or accounting has posted. */
export const cancel = (db: Db, user: User, no: string) => db.tx(async t => {
  const { r } = await lock(t, no);
  need(r.requested_by === user.userId, 403, 'request_not_yours');
  if (r.status === 'ยกเลิก') return;
  changed(['รออนุมัติ', 'รอบัญชี'].includes(r.status));
  // an approved sale that fell through: the item goes back to the status it had
  const kept = await t.q('select * from ams_request_item where request_no = $1 and prev_item_status is not null', [no]);
  for (const k of kept) await changeItem(t, k.item_id, { status: k.prev_item_status }, user.userId);
  await close(t, no, 'ยกเลิก', user, null);
});

/** The items have arrived. movedOn is the real day of the move.
 *  late = yes, that day is right although a newer move is known. */
export const confirm = (db: Db, user: User, no: string, movedOn = today(), late = false) => db.tx(async t => {
  const { r, items } = await lock(t, no);
  need(mayReceive(user, r), 403, r.to_holder ? 'request_not_the_holder' : 'request_not_your_area');
  if (r.status === 'เสร็จ') return;                    // pressed twice, or a colleague was faster
  changed(r.status === 'รออนุมัติ');
  need(r.approved_by, 409, 'request_not_approved');
  need(isDay(movedOn), 422, 'request_bad_day');
  need(movedOn <= today(), 422, 'request_future_day');
  for (const i of items) {
    const code = cannotMove(i);
    if (code) throw new AppError(409, code, { itemId: i.item_id });
    need(late || isNewest(i, movedOn), 409, 'request_before_last_move', { itemId: i.item_id, lastMove: i.last_move });
  }
  for (const i of items) await recordMove(t, user, r, i, movedOn);
  await t.q(`update ams_request set status = 'เสร็จ', confirmed_by = $2, confirmed_at = $3 where request_no = $1`,
    [no, user.userId, now().toISOString()]);
});

export interface Posting { sapDocNo: string | null; fiscalYear: number; effectiveOn: string }
/** Accounting has retired the asset in SAP and enters the document.
 *  The number of SAP is no longer in use from that day. */
export const postRetirement = (db: Db, user: User, no: string, p: Posting) => db.tx(async t => {
  const { r, items } = await lock(t, no);
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  need(![r.requested_by, r.approved_by].includes(user.userId), 403, 'request_own');
  const doc = p.sapDocNo?.trim().padStart(10, '0') || null;
  if (r.status === 'เสร็จ' && r.sap_doc_no === doc && r.posted_by === user.userId) return;
  changed(r.type === 'ตัดออก' && r.status === 'รอบัญชี');
  need(!await foundAgain(t, no), 409, 'request_item_seen');
  const ids = items.map(i => i.item_id);
  const links = await t.q('select * from ams_sap_link where item_id = any($1) and valid_to is null', [ids]);
  need(isDay(p.effectiveOn), 422, 'request_bad_day');
  need(p.effectiveOn <= today(), 422, 'request_future_day');
  // a fiscal year may start in another month than January
  const year = Number(p.effectiveOn.slice(0, 4)), nearby = [year - 1, year, year + 1];
  // something that was never in SAP is closed without a document
  need(doc ? /^\d{10}$/.test(doc) && nearby.includes(p.fiscalYear) : !links.length, 422, 'request_document');
  need(links.every(l => l.valid_from <= p.effectiveOn), 422, 'request_before_sap_number');

  await t.q('update ams_sap_link set valid_to = $2 where item_id = any($1) and valid_to is null', [ids, p.effectiveOn]);
  await t.q('update ams_tag set closed_on = $2, closed_reason = $3 where tag_no = any($1) and closed_on is null',
    [items.map(i => i.tag_no), p.effectiveOn, `ตัดออก ${no}`]);
  for (const id of ids) await changeItem(t, id, { status: 'ตัดออกแล้ว' }, user.userId);
  await t.q(`update ams_request set status = 'เสร็จ', posted_by = $2, posted_on = $3, effective_on = $4,
                                    company_code = $5, fiscal_year = $6, sap_doc_no = $7 where request_no = $1`,
    [no, user.userId, today(), p.effectiveOn, links[0]?.company_code ?? null, doc && p.fiscalYear, doc]);
});
/** Written off as lost, and then somebody saw it (server/count-lines.ts): the request has to be withdrawn. */
const foundAgain = (db: Db, no: string) =>
  db.one('select 1 from ams_request_item where request_no = $1 and found_again', [no]);
