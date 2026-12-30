// Compares SAP with AMS after a reading. Two values that differ do not say who has changed something. That takes a third
// one: what SAP said the time before. It stands in the events of the run, because the copy itself is written over already.
import type { Db } from './db.ts';
import { today } from './clock.ts';
import { enqueue } from './outbox.ts';

/** Every field of every asset this run has read and that AMS and SAP can disagree about. Left out: what is retired, one
 *  record for many items, what is still being built, and items whose request waits for accounting. */
const COMPARED = `
  select i.item_id, l.company_code, l.asset_no, l.sub_no, s.read_at, f.field, f.ams, f.sap
  from ams_sync_log r
  join ams_sap_asset s on s.read_at = r.started_at and s.value_type = 'plan'
  join ams_company c on c.company_code = s.company_code and c.main_area = s.area
  join ams_sap_link l on (l.company_code, l.asset_no, l.sub_no) = (s.company_code, s.asset_no, s.sub_no) and l.valid_to is null
  join ams_item i using (item_id)
  cross join lateral (values
    ('location', i.location, s.location), ('room', i.room, s.room), ('holder_no', i.holder_no, s.holder_no),
    ('tag_no', i.tag_no, s.tag_no),
    -- SAP keeps capitals and no zeros in front, and a number of more than 18 characters is never sent
    ('serial_no', case when length(i.serial_no) > 18 then s.serial_no
                       else regexp_replace(upper(i.serial_no), '^0+(?=[0-9]+$)', '') end, s.serial_no)) f (field, ams, sap)
  where r.run_id = $1 and i.status <> 'ตัดออกแล้ว' and s.deactivation_date is null and s.asset_class <> '00004000'
    and 1 = (select count(*) from ams_sap_link x
             where x.valid_to is null and (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no))
    and not exists (select 1 from ams_request_item join ams_request q using (request_no)
                    where item_id = i.item_id and q.status = 'รอบัญชี')`;

interface Difference {
  item_id: string; company_code: string; asset_no: string; sub_no: string; read_at: string;
  field: string; ams: string | null; sap: string | null;
  just_changed: boolean;                              // SAP said something else in the reading before
  asked: boolean;                                     // somebody has this question on his list already
  messages: number;                                   // how many messages about this field there ever were
  waiting: boolean | null; tried_later: boolean | null; stopped: boolean | null; last_sent: string | null;
}
/** The differences, each with what is known about it: events of this run, open conflicts, messages about the field. */
const differences = (t: Db, runId: number) => t.q<Difference>(
  `select d.*, m.*,
          exists (select 1 from ams_sap_event e where e.run_id = $1 and e.field = d.field
                     and (e.company_code, e.asset_no, e.sub_no) = (d.company_code, d.asset_no, d.sub_no)) as just_changed,
          exists (select 1 from ams_conflict c where (c.item_id, c.field) = (d.item_id, d.field)
                     and c.status <> 'ปิดแล้ว' and c.decision is null) as asked
   from (${COMPARED} and f.ams is distinct from f.sap) d
   cross join lateral (
     select count(*)::int as messages, bool_or(o.status in ('รอส่ง', 'SAP ไม่รับ')) as waiting,
            bool_or(o.sent_at > d.read_at) as tried_later,
            bool_or(o.status = 'ยกเลิก' and c.status <> 'ปิดแล้ว' and c.decision is null) as stopped,
            (array_agg(o.payload->>d.field order by o.message_id desc) filter (where o.tries > 0))[1] as last_sent
     from ams_outbox o left join ams_conflict c using (conflict_id)
     where (o.company_code, o.asset_no, o.sub_no) = (d.company_code, d.asset_no, d.sub_no) and o.payload ? d.field) m
   order by d.item_id, d.field`, [runId]);

/** Runs inside the transaction of a reading, after the new copy was written. */
export async function compareWithItems(t: Db, runId: number) {
  await closeEqual(t, runId);
  for (const d of await differences(t, runId)) {
    const next = whatNext(d), kind = 'เลขป้ายและ serial number';
    if (next === 'send') await enqueue(t, { kind, itemId: d.item_id, effectiveOn: today(), payload: { [d.field]: d.ams } });
    if (next === 'ask') await openConflict(t, d);
  }
}
export function whatNext(d: Difference): 'nothing' | 'send' | 'ask' {
  if (d.asked || d.tried_later) return 'nothing';     // tried_later: the message is newer than this answer of SAP
  if (d.stopped) return 'nothing';                    // it travelled with a field that is in dispute, and waits for its result
  const bySomebody = d.just_changed && d.sap !== d.last_sent;           // our own message changes SAP as well
  if (d.waiting && !bySomebody) return 'nothing';     // the value of AMS is on its way
  // a new record without label or serial number: nobody disagrees, AMS fills it in, once
  if (['tag_no', 'serial_no'].includes(d.field) && !d.sap && !d.just_changed && !d.messages) return 'send';
  return 'ask';
}

async function openConflict(t: Db, d: Difference) {
  // a decision that did not last: the value was changed again before a morning found both sides equal
  await t.q(`update ams_conflict set status = 'ปิดแล้ว' where (item_id, field) = ($1, $2) and status <> 'ปิดแล้ว'`,
    [d.item_id, d.field]);
  const status = d.field === 'holder_no' ? 'รอตัดสิน' : 'รอดูของ';          // who holds a thing is on paper, not on the thing
  const c = await t.one(
    `insert into ams_conflict (item_id, field, ams_value, sap_value, found_at, status)
     values ($1, $2, $3, $4, $5, $6) returning conflict_id`, [d.item_id, d.field, d.ams, d.sap, d.read_at, status]);
  // a message about it would decide before anybody has looked, and later it would stand in the way of the decision
  await t.q(
    `update ams_outbox set status = 'ยกเลิก', last_error = 'พบว่าช่องนี้ไม่ตรงกับ SAP รอคนไปดูของแล้วตัดสิน', conflict_id = $5
     where (company_code, asset_no, sub_no) = ($1, $2, $3) and payload ? $4 and status in ('รอส่ง', 'SAP ไม่รับ')`,
    [d.company_code, d.asset_no, d.sub_no, d.field, c!.conflict_id]);
}
/** Only the daily run closes. A value that was sent an hour ago may be typed over again before the day is out. */
const closeEqual = (t: Db, runId: number) => t.q(
  `update ams_conflict c set status = 'ปิดแล้ว'
   where status <> 'ปิดแล้ว' and exists (select 1 from ams_sync_log where run_id = $1 and mode = 'master')
     and ((item_id, field) in (select item_id, field from (${COMPARED}) x where ams is not distinct from sap)
          or exists (select 1 from ams_item i where i.item_id = c.item_id and i.status = 'ตัดออกแล้ว'))`, [runId]);
