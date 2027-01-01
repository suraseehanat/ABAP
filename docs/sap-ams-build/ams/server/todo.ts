// What waits for this user, for the first page. Each question below answers with
// cards, and a card with nothing to do is left out. It counts what this very
// person can do; what waits for a whole role stands in server/jobs/remind.ts.
import type { CountFollow, Todo, User } from '../shared/types.ts';
import { has, leads, looksAfter } from './auth.ts';
import { now, today } from './clock.ts';
import { aboutOf, maySettle } from './conflict-steps.ts';
import { headsOf, maySign } from './count-people.ts';
import { heldItems } from './count-phone.ts';
import { roundView } from './count-view.ts';
import type { Db } from './db.ts';
import { findItems } from './items.ts';
import { FAILED_RUNS, LATE_DAYS, overdue, staleSince } from './jobs/remind.ts';
import { isOn } from './outbox-rules.ts';

type Row = Record<string, any>;
const ACCOUNTING = 'บัญชีสินทรัพย์';
const ago = (days: number) => today(new Date(now().getTime() - days * 24 * 3600_000));
/** A card is urgent when one of its rows has waited too long. Without a date it is urgent at once. */
const card = (title: string, path: string, rows: Row[], since?: string): Todo =>
  ({ title, path, count: rows.length, urgent: !since || rows.some(r => r[since] < ago(LATE_DAYS)) });

export async function todo(db: Db, user: User): Promise<Todo[]> {
  const questions = [requests, conflicts, counting, afterCount, held, reminders, sap];
  const cards = await Promise.all(questions.map(question => question(db, user)));
  return cards.flat().filter(t => t.count !== 0).sort((a, b) => Number(b.urgent) - Number(a.urgent));
}

async function requests(db: Db, user: User) {
  const open = await db.q(`select r.*, array_agg(item_id) as items from ams_request r join ams_request_item using (request_no)
                           where status in ('รออนุมัติ', 'รอบัญชี') group by r.request_no`);
  const items = await findItems(db, 'i.item_id = any($1)', [open.flatMap(r => r.items)]);
  const costCenter = new Map(items.map(i => [i.item_id, i.cost_center]));
  const refused = await db.q(`select 1 from ams_request where status = 'ไม่อนุมัติ' and requested_by = $1 and closed_at > $2`,
    [user.userId, new Date(now().getTime() - 7 * 24 * 3600_000).toISOString()]);

  const asked = open.filter(r => r.status === 'รออนุมัติ' && !r.approved_by);
  const onTheWay = open.filter(r => r.status === 'รออนุมัติ' && r.approved_by);
  const atAccounting = open.filter(r => r.status === 'รอบัญชี');
  const mine = (r: Row) => r.requested_by === user.userId;
  const myDepartment = (r: Row) => r.items.every((id: string) => leads(user, costCenter.get(id)));
  const toMe = (r: Row) => r.to_holder ? r.to_holder === user.employeeNo
    : looksAfter(user, { plant: r.to_plant, location: r.to_location });
  return [
    card('อนุมัติคำขอ', '/approvals', asked.filter(r => !mine(r) && myDepartment(r)), 'requested_on'),
    card('รับมอบของ', '/receipts', onTheWay.filter(toMe), 'approved_on'),
    card('ลงบัญชีใน SAP ตามคำขอ', '/requests', atAccounting.filter(() => has(user, ACCOUNTING)), 'requested_on'),
    card('คำขอของฉัน รอหัวหน้าแผนกอนุมัติ', '/requests', asked.filter(mine), 'requested_on'),
    card('คำขอของฉัน รอปลายทางรับของ', '/requests', onTheWay.filter(mine), 'approved_on'),
    card('คำขอของฉัน รอบัญชี', '/requests', atAccounting.filter(mine), 'requested_on'),
    { ...card('คำขอของฉัน ไม่ได้รับอนุมัติใน 7 วันที่ผ่านมา', '/requests', refused), urgent: false },
  ];
}
/** The keeper looks at the place and the label, the head of the department knows who holds what. */
async function conflicts(db: Db, user: User) {
  const open = await db.q(`select item_id, field, found_at from ams_conflict where status <> 'ปิดแล้ว' and decision is null`);
  const rows = await findItems(db, 'i.item_id = any($1)', [open.map(o => o.item_id)]);
  const items = new Map(rows.map(i => [i.item_id, i]));
  const mine = open.filter(o => maySettle(user, aboutOf(o.field), items.get(o.item_id)!));
  // location and room are one question
  const questions = new Map(mine.map(o => [o.item_id + aboutOf(o.field), o]));
  return [card('ตรวจข้อมูลที่ไม่ตรงกับ SAP', '/conflicts', [...questions.values()], 'found_at')];
}
/** Areas this user counts, one card each. The number is what nobody has seen yet. */
async function counting(db: Db, user: User): Promise<Todo[]> {
  const areas = await db.q(
    `select a.round_no, a.location, count(e.item_id) filter (where l.line_id is null) as open
     from ams_count_area a join ams_count_round r using (round_no)
     left join ams_count_expected e on (e.round_no, e.location) = (a.round_no, a.location)
     left join ams_count_last l on (l.round_no, l.item_id) = (e.round_no, e.item_id)
     where r.status = 'กำลังนับ' and a.finished_at is null and $1 = any(a.counter) group by 1, 2 order by 2`, [user.userId]);
  return areas.map(a => ({
    title: a.open ? `ตรวจนับพื้นที่ ${a.location}` : `${a.location} นับครบแล้ว เหลือกดจบพื้นที่`,
    path: `/count/${a.round_no}/${a.location}`, count: a.open || null, urgent: false,
  }));
}
/** After the count: what is not where it should be has to be explained, then the head of each area signs. */
async function afterCount(db: Db, user: User): Promise<Todo[]> {
  if (!has(user, 'ผู้ดูแลพื้นที่', 'หัวหน้าแผนก', ACCOUNTING)) return [];
  const cards = [];
  for (const { round_no: no } of await db.q(`select round_no from ams_count_round where status = 'ตามของ'`)) {
    const round = await roundView(db, no), heads = await headsOf(db, no), path = `/rounds/${no}`;
    const open = round.follow.filter(f => !f.answer), placeOf = (f: CountFollow) => (f.want ?? f.found).location;
    const mine = open.filter(f => f.keeperOf ? looksAfter(user, f.keeperOf) : has(user, ACCOUNTING));
    const toSign = round.areas.filter(a => !a.signedBy && maySign(user, heads.get(a.location)?.costCenter)
      && !open.some(f => placeOf(f) === a.location));
    cards.push(card('ตามของที่นับแล้วไม่ตรง', path, mine), card('เซ็นผลนับของพื้นที่', path, toSign));
  }
  return cards;
}
/** Nobody saw it during the count, and this user holds it: a photo from him can settle the matter. */
const held = async (db: Db, user: User) =>
  [card('ถ่ายรูปของที่คุณถือ ตอนนับไม่มีใครเห็น', '/count', (await heldItems(db, user)).filter(h => !h.photos))];
/** What nobody has asked this user for, but the calendar: a month
 *  to confirm, a new place to open, an asset without a thing. */
async function reminders(db: Db, user: User): Promise<Todo[]> {
  if (!has(user, ACCOUNTING, 'ผู้ดูแลระบบ AMS')) return [];
  const own = ['/sap/values', '/codes', '/sap/events'];      // everything else has a card above or below
  return (await overdue(db)).filter(o => has(user, o.who) && own.includes(o.path.split('?')[0]))
    .map(({ title, path, count }) => ({ title, path, count, urgent: true }));
}
/** The machine room of AMS. Only the administrator can repair it. */
async function sap(db: Db, user: User) {
  if (!has(user, 'ผู้ดูแลระบบ AMS')) return [];
  const failed = await db.q(FAILED_RUNS), anHourAgo = new Date(now().getTime() - 3600_000).toISOString();
  const frozen = await db.q(`select 1 from ams_freeze where ${isOn('$1')}`, [now().toISOString()]);
  const late = frozen.length ? [] : await db.q(
    `select 1 from ams_outbox where status = 'รอส่ง' and created_at < $1 and effective_on <= $2`, [anHourAgo, today()]);
  const fresh = await db.one(
    `select 1 from ams_sync_log where mode = 'master' and error is null and finished_at > $1`, [staleSince()]);
  return [
    card('แก้รายการที่ SAP ไม่รับ', '/sap/outbox', await db.q(`select 1 from ams_outbox where status = 'SAP ไม่รับ'`)),
    card('ปลดงดส่งเมื่อเรื่องจบแล้ว', '/sap/outbox', frozen),
    card('รายการที่ค้างส่งเกินหนึ่งชั่วโมง', '/sap/outbox?status=late', late),
    card('อ่านจาก SAP ไม่สำเร็จ', '/sap/sync', failed),
    card('ข้อมูลจาก SAP เก่าเกินหนึ่งวัน', '/sap/sync', fresh || failed.length ? [] : [{}]),
  ];
}
