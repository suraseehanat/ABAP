// Everything that has to reach SAP goes through this queue,
// in the same transaction as the event that caused it.
import { tooLong, UNDER_CONSTRUCTION } from '../shared/sap.ts';
import { now } from './clock.ts';
import type { Db } from './db.ts';

export type Kind = 'ย้ายและส่งมอบ' | 'เลขป้ายและ serial number' | 'ผลตรวจนับ';
export interface Message {
  kind: Kind; itemId: string; effectiveOn: string; requestNo?: string | null;
  payload: Record<string, string | null>;
}

/** Adds a message for the SAP number of the item. Returns
 *  null when there is nothing SAP should hear about. */
export async function enqueue(db: Db, m: Message): Promise<number | null> {
  const link = await db.one(`
    select company_code, asset_no, sub_no, valid_from,
           (select count(*) from ams_sap_link x where x.valid_to is null
            and (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no)) as items,
           exists (select 1 from ams_sap_asset s where s.asset_class = $2
                   and (s.company_code, s.asset_no, s.sub_no) = (l.company_code, l.asset_no, l.sub_no)) as unfinished
    from ams_sap_link l where item_id = $1 and valid_to is null order by valid_from desc limit 1`,
    [m.itemId, UNDER_CONSTRUCTION]);
  if (!link || link.unfinished) return null;          // no number yet, or not an asset yet
  // one record for 50 chairs has no single place
  if (link.items > 1 && m.kind !== 'ผลตรวจนับ') return null;
  const key = [link.company_code, link.asset_no, link.sub_no];
  const effectiveOn = m.effectiveOn < link.valid_from ? link.valid_from : m.effectiveOn;

  const payload = { ...await takeBack(db, key, m.kind, effectiveOn), ...m.payload };
  if (tooLong(payload.serial_no)) delete payload.serial_no;
  if (!Object.keys(payload).length) return null;
  const row = await db.one(
    `insert into ams_outbox (company_code, asset_no, sub_no, kind, effective_on, request_no, payload, created_at)
     values ($1, $2, $3, $4, $5, $6, $7, $8) returning message_id`,
    [...key, m.kind, effectiveOn, m.requestNo ?? null, JSON.stringify(payload), now().toISOString()]);
  return row!.message_id;
}

/** A newer message on the same subject and day replaces the one still waiting, and must carry all its
 *  fields. A label or a serial number has no days in SAP, so there every waiting one is replaced. */
async function takeBack(db: Db, key: string[], kind: Kind, effectiveOn: string): Promise<Message['payload']> {
  const old = await db.q(
    `update ams_outbox set status = 'ยกเลิก', last_error = 'มีรายการใหม่เรื่องเดียวกัน'
     where (company_code, asset_no, sub_no) = ($1, $2, $3) and kind = $4 and status = 'รอส่ง'
       and (effective_on = $5 or kind = 'เลขป้ายและ serial number')
     returning message_id, payload`, [...key, kind, effectiveOn]);
  old.sort((a, b) => a.message_id - b.message_id);    // the newest value of a field wins
  return Object.assign({}, ...old.map(o => o.payload));
}
