// The history of one item: one timeline out of every table that remembers something about it.
// The server sends what happened, the screen makes sentences of it (web/pages/items/history.ts).
import type { HistoryLine } from '../shared/types.ts';
import type { Db } from './db.ts';
import { SHOWN_STATUS } from './request-rules.ts';

const DAY = (at: string) => `(${at} at time zone 'Asia/Bangkok')::date`;
const HISTORY = `
  with line (kind, "on", at, field, "from", "to", ref, note, amount, by, source) as (
    select 'รับของ', received_on, null::timestamptz, null, null, null, null, null, null::numeric, null, 'AMS'
      from ams_item where item_id = $1
    union all
    select 'รับชิ้นส่วน', received_on, null, null, null, null, item_id, name, null, null, 'AMS'
      from ams_item where parent_item_id = $1
    union all
    select 'ใช้เลข SAP', valid_from, null, null, null, ltrim(asset_no, '0') || '-' || sub_no::int, null, reason, null, null, 'AMS'
      from ams_sap_link where item_id = $1
    union all
    select case when from_plant is null then 'ที่ตั้งแรก' else 'ย้าย' end, moved_on, recorded_at, null,
           concat_ws(' / ', coalesce(from_location, from_plant), from_room),
           concat_ws(' / ', coalesce(to_location, to_plant), to_room), request_no, null, null, null, 'AMS'
      from ams_move
      where item_id = $1 and (from_plant, from_location, from_room) is distinct from (to_plant, to_location, to_room)
    union all
    select 'ส่งมอบ', moved_on, recorded_at, null, from_holder, to_holder, request_no, null, null, null, 'AMS'
      from ams_move where item_id = $1 and from_holder is distinct from to_holder
    union all
    select 'พิมพ์ป้าย', ${DAY('printed_at')}, printed_at, copy_no::text, null, tag_no, null, reason, null, printed_by, 'AMS'
      from ams_tag_print join ams_item using (tag_no) where item_id = $1
    union all
    select 'ขอ' || type, requested_on, null, null, null, ${SHOWN_STATUS}, request_no,
           concat_ws(' เอกสาร SAP ', reason, ltrim(sap_doc_no, '0')), null, requested_by, 'AMS'
      from ams_request join ams_request_item using (request_no) where item_id = $1 and status <> 'ร่าง'
    union all
    select 'ตรวจนับ', ${DAY('counted_at')}, counted_at, null, null, result, round_no,
           concat_ws(' / ', found_location, found_room), null, counted_by, 'AMS'
      from ams_count_line where item_id = $1
    union all
    select 'แก้ข้อมูล', ${DAY('changed_at')}, changed_at, field, old_value, new_value, null, null, null, changed_by, 'AMS'
      from ams_audit where table_name = 'ams_item' and row_key = $1
       and field in ('name', 'category', 'serial_no', 'warranty_end', 'status')
    union all
    select kind, coalesce(event_date, ${DAY('started_at')}), started_at, field, old_value, new_value,
           ltrim(asset_no, '0') || '-' || sub_no::int, null, amount, null, 'SAP'
      from ams_sap_event join ams_sync_log using (run_id)
      where (company_code, asset_no, sub_no) in (select company_code, asset_no, sub_no from ams_sap_link where item_id = $1))
  select line.*, coalesce(name, by) as by from line left join ams_user on user_id = by
  where "on" is not null order by "on" desc, at desc nulls last`;

export async function historyOf(db: Db, itemId: string, money: boolean): Promise<HistoryLine[]> {
  const lines = await db.q<HistoryLine>(HISTORY, [itemId]);
  if (money) return lines;
  // an event can carry an amount in three places, and all of them go
  return lines.map(({ amount, ...l }) => l.field === 'apc' || l.field === 'nbv' ? { ...l, from: null, to: null } : l);
}
