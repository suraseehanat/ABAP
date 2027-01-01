// Compares SAP with AMS after a reading. Two values that differ do not say who has
// changed something. That takes a third one: what SAP said the time before. It
// stands in the events of the run, because the copy itself is written over already.
import { agree, same, UNDER_CONSTRUCTION } from '../shared/sap.ts';
import { today } from './clock.ts';
import type { Db } from './db.ts';
import { enqueue } from './outbox.ts';

interface Pair {
  item_id: string; company_code: string; asset_no: string; sub_no: string; read_at: string;
  field: string; ams: string | null; sap: string | null;
}
/** Every field of every asset this run has read and that AMS and SAP can
 *  disagree about. Left out: what is retired, one record for many items, what
 *  is still being built, and items whose request waits for accounting. */
const pairs = (t: Db, runId: number) => t.q<Pair>(
  `select i.item_id, l.company_code, l.asset_no, l.sub_no, s.read_at, f.field, f.ams, f.sap
   from ams_sync_log r
   join ams_sap_asset s on s.read_at = r.started_at and s.value_type = 'plan'
   join ams_company c on c.company_code = s.company_code and c.main_area = s.area
   join ams_sap_link l on (l.company_code, l.asset_no, l.sub_no) = (s.company_code, s.asset_no, s.sub_no) and l.valid_to is null
   join ams_item i using (item_id)
   cross join lateral (values
     ('location', i.location, s.location), ('room', i.room, s.room), ('holder_no', i.holder_no, s.holder_no),
     ('tag_no', i.tag_no, s.tag_no), ('serial_no', i.serial_no, s.serial_no)) f (field, ams, sap)
   where r.run_id = $1 and i.status <> 'ตัดออกแล้ว' and s.deactivation_date is null and s.asset_class <> $2
     and 1 = (select count(*) from ams_sap_link x
              where x.valid_to is null and (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no))
     and not exists (select 1 from ams_request_item join ams_request q using (request_no)
                     where item_id = i.item_id and q.status = 'รอบัญชี')
   order by i.item_id, f.field`, [runId, UNDER_CONSTRUCTION]);

/** What is known about a difference: events of this run, open conflicts, messages about the field. */
interface Facts {
  just_changed: boolean;                              // SAP said something else in the reading before
  asked: boolean;                                     // somebody has this question on his list already
  waiting: boolean | null; tried_later: boolean | null; stopped: boolean | null;
  // all about this field, newest first
  messages: { value: string | null; tried: boolean; sent: boolean }[];
}
const factsAbout = async (t: Db, runId: number, p: Pair) => (await t.one<Facts>(
  `select exists (select 1 from ams_sap_event where run_id = $1 and field = $2
                     and (company_code, asset_no, sub_no) = ($3, $4, $5)) as just_changed,
          exists (select 1 from ams_conflict where (item_id, field) = ($6, $2)
                     and status <> 'ปิดแล้ว' and decision is null) as asked,
          bool_or(o.status in ('รอส่ง', 'SAP ไม่รับ')) as waiting, bool_or(o.sent_at > $7) as tried_later,
          bool_or(o.status = 'ยกเลิก' and c.status <> 'ปิดแล้ว' and c.decision is null) as stopped,
          coalesce(json_agg(json_build_object('value', o.payload->>$2, 'tried', o.tries > 0, 'sent', o.status = 'ส่งแล้ว')
                            order by o.message_id desc) filter (where message_id is not null), '[]') as messages
   from ams_outbox o left join ams_conflict c using (conflict_id)
   where (o.company_code, o.asset_no, o.sub_no) = ($3, $4, $5) and o.payload ? $2`,
  [runId, p.field, p.company_code, p.asset_no, p.sub_no, p.item_id, p.read_at]))!;

/** Runs inside the transaction of a reading, after the new copy was written. */
export async function compareWithItems(t: Db, runId: number) {
  const all = await pairs(t, runId);
  await closeEqual(t, runId, all.filter(p => agree(p.field, p.ams, p.sap)));
  for (const p of all.filter(p => !agree(p.field, p.ams, p.sap))) {
    const next = whatNext({ ...p, ...await factsAbout(t, runId, p) }), kind = 'เลขป้ายและ serial number';
    if (next === 'send') await enqueue(t, { kind, itemId: p.item_id, effectiveOn: today(), payload: { [p.field]: p.ams } });
    if (next === 'ask') await openConflict(t, p);
  }
}
export function whatNext(d: Pick<Pair, 'field' | 'sap'> & Facts): 'nothing' | 'send' | 'ask' {
  // tried_later: the message is newer than this answer of SAP
  if (d.asked || d.tried_later) return 'nothing';
  // it travelled with a field that is in dispute, and waits for its result
  if (d.stopped) return 'nothing';
  const bySomebody = d.just_changed && !isOurs(d);
  if (d.waiting && !bySomebody) return 'nothing';     // the value of AMS is on its way
  // a new record without label or serial number: nobody disagrees, AMS fills it in, once
  if (['tag_no', 'serial_no'].includes(d.field) && !d.sap && !d.just_changed && !d.messages.length) return 'send';
  return 'ask';
}
/** Our own messages change SAP as well, also those whose answer was lost. What stood in SAP before the
 *  last answer cannot come back by itself, so only the messages since then can explain a change. */
function isOurs({ field, sap, messages }: Pick<Pair, 'field' | 'sap'> & Facts): boolean {
  const answered = messages.findIndex(m => m.sent);
  const possible = answered < 0 ? messages : messages.slice(0, answered + 1);
  return possible.some(m => m.tried && same(field, m.value, sap));
}

async function openConflict(t: Db, d: Pair) {
  // a decision that did not last: the value was changed again before a morning found both sides equal
  await t.q(`update ams_conflict set status = 'ปิดแล้ว' where (item_id, field) = ($1, $2) and status <> 'ปิดแล้ว'`,
    [d.item_id, d.field]);
  // who holds a thing is on paper, not on the thing
  const status = d.field === 'holder_no' ? 'รอตัดสิน' : 'รอดูของ';
  const c = await t.one(
    `insert into ams_conflict (item_id, field, ams_value, sap_value, found_at, status)
     values ($1, $2, $3, $4, $5, $6) returning conflict_id`, [d.item_id, d.field, d.ams, d.sap, d.read_at, status]);
  // a message about it would decide before anybody has looked,
  // and later it would stand in the way of the decision
  await stopMessages(t, d, d.field, c!.conflict_id, 'พบว่าช่องนี้ไม่ตรงกับ SAP รอคนไปดูของแล้วตัดสิน');
}
/** Cancels what is still to be sent about a field of an asset. The other
 *  fields of these messages travel with the decision of the conflict. */
export const stopMessages = (t: Db, k: Record<string, any>, field: string, conflictId: number, why: string) => t.q(
  `update ams_outbox set status = 'ยกเลิก', last_error = $6, conflict_id = $5
   where (company_code, asset_no, sub_no) = ($1, $2, $3) and payload ? $4 and status in ('รอส่ง', 'SAP ไม่รับ')`,
  [k.company_code, k.asset_no, k.sub_no, field, conflictId, why]);

/** Only the daily run closes. A value that was sent an hour
 *  ago may be typed over again before the day is out. */
const closeEqual = (t: Db, runId: number, equal: Pair[]) => t.q(
  `update ams_conflict c set status = 'ปิดแล้ว'
   where status <> 'ปิดแล้ว' and exists (select 1 from ams_sync_log where run_id = $1 and mode = 'master')
     and ((item_id, field) in (select * from unnest($2::varchar[], $3::varchar[]))
          or exists (select 1 from ams_item i where i.item_id = c.item_id and i.status = 'ตัดออกแล้ว'))`,
  [runId, equal.map(p => p.item_id), equal.map(p => p.field)]);
