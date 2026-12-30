// Everything that has to reach SAP goes through this queue, in the same transaction as the event that caused it.
import type { Db } from './db.ts';
import { now } from './clock.ts';

export type Kind = 'ย้ายและส่งมอบ' | 'เลขป้ายและ serial number' | 'ผลตรวจนับ';
export interface Message { kind: Kind; itemId: string; effectiveOn: string; requestNo?: string | null; payload: Record<string, string | null> }

/** Adds a message for the SAP number of the item. Returns null when there is nothing SAP should hear about. */
export async function enqueue(db: Db, m: Message): Promise<number | null> {
  const link = await db.one(
    `select l.company_code, l.asset_no, l.sub_no, l.valid_from,
            (select count(*) from ams_sap_link x where (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no) and x.valid_to is null) as items,
            exists (select 1 from ams_sap_asset s where (s.company_code, s.asset_no, s.sub_no) = (l.company_code, l.asset_no, l.sub_no) and s.asset_class = '00004000') as under_construction
     from ams_sap_link l where l.item_id = $1 and l.valid_to is null`, [m.itemId]);
  if (!link || link.under_construction) return null;                       // no number yet, or not an asset yet
  if (link.items > 1 && m.kind !== 'ผลตรวจนับ') return null;               // one record for 50 chairs has no single place
  const key = [link.company_code, link.asset_no, link.sub_no];
  const effectiveOn = m.effectiveOn < link.valid_from ? link.valid_from : m.effectiveOn;

  // a newer message on the same subject and day replaces the one still waiting, and must carry all its fields
  const old = await db.q(`select message_id, payload from ams_outbox where status = 'รอส่ง' and kind = $4 and effective_on = $5
                          and (company_code, asset_no, sub_no) = ($1, $2, $3) for update`, [...key, m.kind, effectiveOn]);
  let payload = m.payload;
  for (const o of old) {
    payload = { ...o.payload, ...payload };
    await db.q(`update ams_outbox set status = 'ยกเลิก', last_error = 'มีรายการใหม่เรื่องเดียวกันของวันเดียวกัน' where message_id = $1`, [o.message_id]);
  }
  const row = await db.one(
    `insert into ams_outbox (kind, company_code, asset_no, sub_no, effective_on, request_no, payload, created_at)
     values ($4, $1, $2, $3, $5, $6, $7, $8) returning message_id`,
    [...key, m.kind, effectiveOn, m.requestNo ?? null, JSON.stringify(payload), now().toISOString()]);
  return row!.message_id;
}
