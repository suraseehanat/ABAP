// Sends the queue to SAP, every quarter of an hour. No transaction is open while SAP
// is working: a message is first marked as tried, then sent, then its answer is
// written down. If AMS stops in between, the message looks like one without an answer.
import type { AssetKey } from '../../shared/types.ts';
import { isKnown, meaningOf } from '../../shared/sap-messages.ts';
import { now, today } from '../clock.ts';
import type { Db } from '../db.ts';
import { freeze } from '../freezes.ts';
import { goesFirst, isOn, UNDER_WAY } from '../outbox-rules.ts';
import { sap, SapError, type Change } from '../sap/index.ts';
import { readOne } from './sync.ts';

type Message = Record<string, any>;                   // one row of ams_outbox
const KIND: Record<string, Change['kind']> = {
  'ย้ายและส่งมอบ': 'MOVE', 'เลขป้ายและ serial number': 'TAG', 'ผลตรวจนับ': 'COUNT',
};
// two hours of rounds, also those in which SAP did not answer at all
const LOCKED_ROUNDS = 8;
// so many messages in a row without a real answer: SAP is in trouble
const SILENT = 3;
const NOT_THERE = /^(ECONNREFUSED|ENOTFOUND|EAI_AGAIN|EHOSTUNREACH|ENETUNREACH)/;

type Outcome = 'sent' | 'waiting' | 'refused' | 'silent' | 'not there' | 'stopped';
export interface SendRound { roundId: number; sent: number; waiting: number; refused: number }

/** Every message that is due gets one try. */
export async function sendRound(db: Db): Promise<SendRound> {
  const startedAt = now().toISOString();
  const round = await db.one('insert into ams_send_round (started_at) values ($1) returning round_id', [startedAt]);
  const count = { sent: 0, waiting: 0, refused: await refuseClosedYears(db) };
  let silent = 0;
  for (let m; silent < SILENT && (m = await take(db, startedAt));) {
    const outcome = await send(db, m);
    count[outcome === 'sent' || outcome === 'refused' ? outcome : 'waiting']++;
    if (outcome === 'stopped' || outcome === 'not there') break;
    silent = outcome === 'silent' ? silent + 1 : 0;
  }
  await db.q('update ams_send_round set finished_at = $2, sent = $3, waiting = $4, refused = $5 where round_id = $1',
    [round!.round_id, now().toISOString(), count.sent, count.waiting, count.refused]);
  return { roundId: round!.round_id, ...count };
}

/** SAP would refuse a place or a holder in a closed year.
 *  Labels and counting dates have no intervals, they may go. */
const refuseClosedYears = async (db: Db) => (await db.q(
  `update ams_outbox o set status = 'SAP ไม่รับ', sap_msg_id = null, sap_msg_no = null, last_error = 'closed_year'
   from ams_company c where c.company_code = o.company_code and o.status = 'รอส่ง' and o.kind = 'ย้ายและส่งมอบ'
    and extract(year from o.effective_on) <= c.last_closed_year returning message_id`)).length;

/** Takes the next message and counts the try, in one statement. What has waited
 *  longest for a try comes first, so a message that never gets an answer does not
 *  keep the others from going. Two senders never get the same one: a locked row is
 *  skipped, and what was tried shortly before the round may still be under way. */
const take = (db: Db, startedAt: string) => db.one<Message>(
  `update ams_outbox set tries = tries + 1, sent_at = $1, sap_msg_id = null, sap_msg_no = null, last_error = 'no_answer'
   where message_id = (
     select message_id from ams_outbox o
     where status = 'รอส่ง' and effective_on <= $2 and (sent_at is null or sent_at < $3)
       and not exists (select 1 from ams_freeze f where f.company_code = o.company_code and ${isOn('$1')})
       and not exists (select 1 from ams_outbox older where ${goesFirst('$2', '$3')})
     order by sent_at nulls first, message_id limit 1 for update skip locked)
   returning *`, [now().toISOString(), today(), new Date(Date.parse(startedAt) - UNDER_WAY).toISOString()]);

/** After a lost answer the same message simply goes again. SAP
 *  remembers its number, gives the old answer and writes nothing. */
async function send(db: Db, m: Message): Promise<Outcome> {
  try {
    const { done } = await sap.change(changeOf(m));
    if (!done) throw new SapError('service', 'SAP answered without saying done');
  } catch (e) {
    return failed(db, m, e instanceof SapError ? e : new SapError('service', String(e)));
  }
  // Somebody may have cancelled it in the meantime, but SAP has it now. sent_at becomes
  // the time of the answer: a reading that began before does not know about the change yet
  await db.q(`update ams_outbox set status = 'ส่งแล้ว', last_error = null, sent_at = $2 where message_id = $1`,
    [m.message_id, now().toISOString()]);
  // for the screens. If it fails, the next morning reads it
  await readOne(db, keyOf(m)).catch(() => { });
  return 'sent';
}
export const keyOf = (m: Message): AssetKey => ({ companyCode: m.company_code, assetNo: m.asset_no, subNo: m.sub_no });
const changeOf = (m: Message): Change => ({
  message_id: String(m.message_id), kind: KIND[m.kind],
  company_code: m.company_code, asset_no: m.asset_no, sub_no: m.sub_no,
  effective_on: m.effective_on, fields: Object.keys(m.payload).join(','), ...m.payload,
});

async function failed(db: Db, m: Message, e: SapError): Promise<Outcome> {
  const number = e.id ? `${e.id} ${e.no}` : '';
  // A number we have no words for counts only when SAP has refused the change (400).
  // After a breakdown (500) nobody knows whether SAP has saved, so the message stays
  const said = !!number && (e.kind === 'refused' || isKnown(number));
  const silent = e.kind === 'unreachable' ? 'no_answer' : e.kind === 'login' ? 'login' : 'service';
  const code = said ? number : silent;
  const meaning = meaningOf(code), forgotten = code === 'AA 003' && m.tries >= LOCKED_ROUNDS;
  const waits = meaning.then === 'stop' || (meaning.then === 'again' && !forgotten);
  const text = (said ? e.message : `${code}: ${`${number} ${e.message}`.trim()}`).slice(0, 220);
  await db.q(
    `update ams_outbox set status = $2, sap_msg_id = $3, sap_msg_no = $4, last_error = $5
     where message_id = $1 and status = 'รอส่ง'`,
    [m.message_id, waits ? 'รอส่ง' : 'SAP ไม่รับ', said ? e.id : null, said ? e.no : null, text]);
  if (meaning.then === 'stop') {
    await freeze(db, meaning.what);                   // the next message would fail for the same reason
    return 'stopped';
  }
  if (!waits) return 'refused';
  if (code === 'AA 003') return 'waiting';            // SAP has answered, only this asset is not free
  return NOT_THERE.test(e.message) ? 'not there' : 'silent';
}
