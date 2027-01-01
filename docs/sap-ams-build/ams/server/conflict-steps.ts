// How a conflict ends: somebody goes to the thing and looks, then the one who answers for the field decides.
import { same } from '../shared/sap.ts';
import type { AssetKey, Seen, User } from '../shared/types.ts';
import { tagFromScan } from '../shared/tag.ts';
import { leads, looksAfter } from './auth.ts';
import { now, today } from './clock.ts';
import { stopMessages } from './conflicts.ts';
import { audit, type Db } from './db.ts';
import { AppError, need } from './http.ts';
import { changeItem } from './items.ts';
import { enqueue, type Kind } from './outbox.ts';
import { askRows, cannotMove } from './request-rules.ts';
import { sap, SapError } from './sap/index.ts';

type Row = Record<string, any>;
export type Side = 'AMS' | 'SAP';
/** What people ask about. Location and room are one question: where does it stand? */
export const ABOUT: Record<string, string[]> = {
  'ที่ตั้ง': ['location', 'room'], 'ผู้ถือครอง': ['holder_no'], 'เลขป้าย': ['tag_no'], 'Serial number': ['serial_no'],
};
export const aboutOf = (field: string) => Object.keys(ABOUT).find(a => ABOUT[a].includes(field))!;
const IN_COPY: Record<string, string> = {
  location: 'sap_location', room: 'sap_room', holder_no: 'sap_holder', tag_no: 'sap_tag', serial_no: 'sap_serial',
};
export const valueOf = (item: Row, side: Side, field: string): string | null => item[side === 'AMS' ? field : IN_COPY[field]];

/** The keeper of either place: the thing may already stand
 *  in the area SAP names. The head knows who holds what. */
export const maySettle = (u: User, about: string, item: Row) => about === 'ผู้ถือครอง' ? leads(u, item.cost_center)
  : looksAfter(u, { plant: item.plant, location: item.location })
    || (item.sap_location && looksAfter(u, { plant: item.sap_plant, location: item.sap_location }));

// rows: one of ams_conflict for each field
interface Case { about: string; item: Row; rows: Row[] }
/** All open rows about the same question, and the item as it is now. The item is locked first,
 *  as in a move: so two people take turns, and nobody waits for a row the other one holds. */
async function loadCase(db: Db, user: User, id: number): Promise<Case> {
  await db.q('select 1 from ams_item where item_id = (select item_id from ams_conflict where conflict_id = $1) for update', [id]);
  const one = await db.one(`select * from ams_conflict where conflict_id = $1 and status <> 'ปิดแล้ว'`, [id]);
  if (!one) throw new AppError(404, 'conflict_unknown');
  const about = aboutOf(one.field);
  const rows = await db.q(`select * from ams_conflict where item_id = $1 and field = any($2) and status <> 'ปิดแล้ว'
                             and decision is not distinct from $3 order by conflict_id for update`,
    [one.item_id, ABOUT[about], one.decision]);
  const [item] = await askRows(db, 'i.item_id = $1', [one.item_id]);
  need(maySettle(user, about, item), 403, 'conflict_not_yours');
  // retired since the morning
  need(item.asset_no && item.status !== 'ตัดออกแล้ว', 409, 'sync_no_number');
  return { about, item, rows };
}

/** Somebody stood in front of the thing. Seeing it again
 *  replaces what was seen before, until the decision is made. */
export const see = (db: Db, user: User, id: number, seen: Seen) => db.tx(async t => {
  const c = await loadCase(t, user, id), values = whatWasSeen(c, seen);
  need(!c.rows[0].decision, 409, 'conflict_decided');
  for (const r of c.rows)
    await t.q(`update ams_conflict set status = 'รอตัดสิน', seen_value = $2, seen_by = $3, seen_at = $4 where conflict_id = $1`,
      [r.conflict_id, values[r.field], user.userId, now().toISOString()]);
});
function whatWasSeen({ about, item }: Case, seen: Seen): Record<string, string | null> {
  if (about === 'ที่ตั้ง') {
    need(seen.place === 'AMS' || seen.place === 'SAP', 400, 'conflict_place');
    // the label proves that the one who answers stands beside the thing
    need(!item.tag_no || tagFromScan(seen.tag ?? '') === item.tag_no, 409, 'conflict_other_item');
    return Object.fromEntries(ABOUT[about].map(f => [f, valueOf(item, seen.place!, f)]));
  }
  if (about === 'เลขป้าย') {
    const tag = tagFromScan(seen.tag ?? '');
    need(tag, 400, 'bad_number');
    return { tag_no: tag };
  }
  const serial = seen.serialNo?.trim() ?? '';
  need(about === 'Serial number' && serial && serial.length <= 30, 400, 'item_bad_value');
  return { serial_no: serial };
}

/** AMS is right: its value goes to SAP again. SAP is right: the item takes the value of SAP. */
export async function decide(db: Db, user: User, id: number, side: Side) {
  const asked = await db.tx(t => loadCase(t, user, id));
  if (isDecided(asked, side)) return;
  checkDecision(asked, side);
  // SAP is asked before the transaction that writes begins
  const day = MOVES.includes(asked.about) ? await sinceWhen(db, asked) : today();
  await db.tx(async t => {
    const c = await loadCase(t, user, id);
    if (isDecided(c, side)) return;                   // a colleague was faster
    checkDecision(c, side);
    if (side === 'SAP') await takeFromSap(t, user, c, day);
    await sendValues(t, c, side, day);
    for (const r of c.rows) {
      await t.q('update ams_conflict set decision = $2, decided_by = $3 where conflict_id = $1',
        [r.conflict_id, WORD[side], user.userId]);
      await audit(t, 'ams_conflict', String(r.conflict_id), 'decision', null, WORD[side], user.userId, now());
    }
  });
}
const WORD = { AMS: 'AMS ถูก', SAP: 'SAP ถูก' }, MOVES = ['ที่ตั้ง', 'ผู้ถือครอง'];
function isDecided({ rows }: Case, side: Side) {
  need(!rows[0].decision || rows[0].decision === WORD[side], 409, 'conflict_decided');
  return !!rows[0].decision;
}
export const wasSeen = (item: Row, rows: Row[], side: Side) =>
  rows.every(r => r.seen_at && same(r.field, r.seen_value, valueOf(item, side, r.field)));
function checkDecision({ about, item, rows }: Case, side: Side) {
  if (about !== 'ผู้ถือครอง') {
    need(rows.every(r => r.seen_at), 409, 'conflict_look_first');
    need(wasSeen(item, rows, side), 409, 'conflict_not_seen');
  }
  const obstacle = side === 'SAP' && cannotMove(item);
  if (obstacle) throw new AppError(409, obstacle);
}

const DAY = 24 * 3600_000;
const after = (day: string, days: number) => new Date(Date.parse(day) + days * DAY).toISOString().slice(0, 10);
/** The later one of the last move in AMS and the first day on which SAP says what it
 *  says today. An interval begins there, and only that interval has to be corrected.
 *  SAP answers for one day at a time, so a few questions find the day. */
async function sinceWhen(db: Db, { about, item }: Case): Promise<string> {
  const { from } = (await db.one(
    `select greatest(valid_from, (select max(moved_on) from ams_move m where m.item_id = l.item_id)) as from
     from ams_sap_link l where item_id = $1 and valid_to is null`, [item.item_id]))!;
  const key: AssetKey = { companyCode: item.company_code, assetNo: item.asset_no, subNo: item.sub_no };
  const said = (day: string) => sap.asset(key, day).then(
    (a: Row) => ABOUT[about].map(f => a[f]).join(' / '),
    e => { throw e instanceof SapError ? new AppError(502, `sap_${e.kind}`) : e; });
  let before = from as string, since = today();
  const saidNow = await said(since);
  if (await said(before) === saidNow) return before;
  for (let days; (days = (Date.parse(since) - Date.parse(before)) / DAY) > 1;) {
    const middle = after(before, Math.floor(days / 2));
    if (await said(middle) === saidNow) since = middle; else before = middle;
  }
  return since;
}

/** The item takes over what SAP says, with a line in the history of its moves and in
 *  the audit trail. A newer message about it would write the value of AMS over it. */
async function takeFromSap(t: Db, user: User, { about, item, rows }: Case, day: string) {
  for (const f of ABOUT[about]) await stopMessages(t, item, f, rows[0].conflict_id, WORD.SAP);
  const to = Object.fromEntries(ABOUT[about].map(f => [f, valueOf(item, 'SAP', f)]));
  if (about === 'ที่ตั้ง') to.plant = item.sap_plant;
  await changeItem(t, item.item_id, to, user.userId).catch(e => {
    // the keys of the database know every place and every label of AMS
    if (!String(e.code).startsWith('23')) throw e;
    throw new AppError(409, 'conflict_not_in_ams');
  });
  if (!MOVES.includes(about)) return;
  const is = { ...item, ...to };
  await t.q(
    `insert into ams_move (item_id, from_plant, from_location, from_room, from_holder,
                           to_plant, to_location, to_room, to_holder, moved_on, recorded_at)
     values ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11)`,
    [item.item_id, item.plant, item.location, item.room, item.holder_no,
      is.plant, is.location, is.room, is.holder_no, day, now().toISOString()]);
}

/** One message with the value of AMS, if AMS is right, and with
 *  every other field that was stopped together with it. */
async function sendValues(t: Db, { about, item, rows }: Case, side: Side, day: string) {
  const stopped = await t.q(
    `select distinct name from ams_outbox, jsonb_object_keys(payload) k (name) where status = 'ยกเลิก' and conflict_id = any($1)
        and not exists (select 1 from ams_conflict c where (c.item_id, c.field) = ($2, name) and c.status <> 'ปิดแล้ว')`,
    [rows.map(r => r.conflict_id), item.item_id]);
  const others = stopped.map(s => s.name).filter(f => !ABOUT[about].includes(f));
  const fields = [...(side === 'AMS' ? ABOUT[about] : []), ...others];
  if (!fields.length) return;
  const kind: Kind = MOVES.includes(about) ? 'ย้ายและส่งมอบ' : 'เลขป้ายและ serial number';
  const payload = Object.fromEntries(fields.map(f => [f, item[f]]));
  const id = await enqueue(t, { kind, itemId: item.item_id, effectiveOn: day, payload });
  await t.q('update ams_outbox set conflict_id = $2 where message_id = $1', [id, rows[0].conflict_id]);
}
