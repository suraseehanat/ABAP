// What the pages show of the queue: the list with what needs somebody on top, one message, and what SAP has now.
import type { InSap, OutboxLine, OutboxMessage, OutboxPage, OutboxStatus, User } from '../shared/types.ts';
import { has } from './auth.ts';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';
import { listFreezes } from './freezes.ts';
import { AppError } from './http.ts';
import { sap, SapError } from './sap/index.ts';

const PAGE = 50, MINUTE = 60_000, QUARTER = 15 * MINUTE, HOUR = 60 * MINUTE;
const LATE = 'late';                                  // a filter that is not a status: waiting for more than an hour

/** The messages, named by the item that used the number on the day of effect. A number of fifty chairs has one name, no item. */
const LINES = `
  select o.message_id as "messageId", kind, o.company_code as "companyCode", o.asset_no as "assetNo", o.sub_no as "subNo",
         effective_on as "effectiveOn", request_no as "requestNo", conflict_id, payload, status, tries,
         created_at as "createdAt", sent_at as "sentAt", sap_msg_id || ' ' || sap_msg_no as "sapMsg", last_error as "lastError",
         i.*, w.id as "waitsFor", h.reason as "heldBy",
         status = 'รอส่ง' and created_at < $1 and h.reason is null as late
  from ams_outbox o
  cross join lateral (
    select case when status <> 'รอส่ง' then null
                when exists (select 1 from ams_freeze f where f.company_code = o.company_code
                               and starts_at <= $3 and released_at is null) then 'freeze'
                when effective_on > $2 then 'day' end as reason) h
  cross join lateral (
    select count(*)::int as items, coalesce(min(name), '-') as "itemName",
           case when count(*) = 1 then min(item_id) end as "itemId", case when count(*) = 1 then min(tag_no) end as "tagNo"
    from ams_sap_link l join ams_item using (item_id)
    where (l.company_code, l.asset_no, l.sub_no) = (o.company_code, o.asset_no, o.sub_no)
      and o.effective_on between valid_from and coalesce(valid_to, 'infinity')) i
  left join lateral (
    select min(message_id) as id from ams_outbox older
    where o.status = 'รอส่ง' and older.message_id < o.message_id and older.status in ('รอส่ง', 'SAP ไม่รับ')
      and (older.company_code, older.asset_no, older.sub_no) = (o.company_code, o.asset_no, o.sub_no)) w on true`;
const moment = () => [new Date(now().getTime() - HOUR).toISOString(), today(), now().toISOString()];

export interface Filter { status: string | null; from: string | null; to: string | null; page: number }
export async function outboxPage(db: Db, f: Filter): Promise<OutboxPage> {
  const lines = `(${LINES}) m where "effectiveOn" between coalesce($4::date, '-infinity') and coalesce($5::date, 'infinity')`;
  const params = [...moment(), f.from, f.to];
  const chosen = `${lines} and ($6::varchar is null or status = $6 or ($6 = '${LATE}' and late))`;
  const all = [...params, f.status];
  const rows = await db.q<OutboxLine>(
    `select * from ${chosen}
     order by case status when 'SAP ไม่รับ' then 1 when 'รอส่ง' then 2 else 3 end, late desc, "messageId" desc
     limit ${PAGE} offset $7`, [...all, (f.page - 1) * PAGE]);
  const { total } = (await db.one(`select count(*)::int as total from ${chosen}`, all))!;
  const counts = await db.q(`select status, count(*)::int as n from ${lines} group by status`, params);
  const last: string | null = (await db.one('select max(started_at) as at from ams_send_round'))!.at, time = now().getTime();
  return {
    rows, total, pageSize: PAGE, counts: Object.fromEntries(counts.map(c => [c.status as OutboxStatus, c.n])),
    lastRound: last, nextRound: new Date((Math.floor(time / QUARTER) + 1) * QUARTER).toISOString(),
    standsStill: !last || time - Date.parse(last) > QUARTER + 5 * MINUTE, freezes: await listFreezes(db),
  };
}

export async function outboxMessage(db: Db, user: User, id: number): Promise<OutboxMessage> {
  const m = await db.one<OutboxLine & { conflict_id: number | null }>(
    `select * from (${LINES}) m where "messageId" = $4`, [...moment(), id]);
  if (!m) throw new AppError(404, 'outbox_unknown');
  const { conflict_id: conflictId, ...line } = m, roundNo = m.payload.count_note ?? null;
  // whom to ask about it: who wanted the move, who decided the conflict, who closed the round
  const by = await db.one(
    `select coalesce(u.name, p.id) as name from (
       select requested_by as id from ams_request where request_no = $1
       union all select decided_by from ams_conflict where conflict_id = $2 and $1::varchar is null
       union all select changed_by from ams_audit
                 where table_name = 'ams_count_round' and row_key = $3 and new_value = 'ปิดแล้ว') p
     left join ams_user u on u.user_id = p.id where p.id is not null limit 1`, [m.requestNo, conflictId, roundNo]);
  const { last_closed_year: closed } = (await db.one('select * from ams_company where company_code = $1', [m.companyCode]))!;
  return {
    ...line, origin: { requestNo: m.requestNo, conflictId, roundNo, by: by?.name ?? null },
    openFrom: `${closed + 1}-01-01`, today: today(), mayAct: has(user, 'ผู้ดูแลระบบ AMS'),
  };
}

/** Asks SAP while somebody looks at the page: maybe an accountant has repaired it already. */
export async function inSap(db: Db, id: number): Promise<InSap> {
  const m = await db.one('select * from ams_outbox where message_id = $1', [id]);
  if (!m) throw new AppError(404, 'outbox_unknown');
  const pick = (row: Record<string, any>) =>                  // SAP does not tell us every field we can write
    Object.fromEntries(Object.keys(m.payload).filter(f => f in row).map(f => [f, row[f]]));
  try {
    const row = await sap.asset({ companyCode: m.company_code, assetNo: m.asset_no, subNo: m.sub_no }, today());
    return { live: true, readAt: now().toISOString(), values: pick(row) };
  } catch (e) {
    if (!(e instanceof SapError)) throw e;
    const copy = await db.one(
      `select * from ams_sap_asset where (company_code, asset_no, sub_no) = ($1, $2, $3) and value_type = 'plan'
       order by value_date desc limit 1`, [m.company_code, m.asset_no, m.sub_no]);
    return { live: false, readAt: copy?.read_at ?? null, values: copy ? pick(copy) : {} };
  }
}
