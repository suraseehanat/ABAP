// What the administrator can do with a message: send it again, give it another day, or cancel it. Nobody
// changes its values: they come from a move or a count, and what was sent has to agree with what was done.
import { isDay } from '../shared/day.ts';
import type { User } from '../shared/types.ts';
import { now, today } from './clock.ts';
import { audit, type Db } from './db.ts';
import { AppError, need } from './http.ts';
import { UNDER_WAY } from './outbox-rules.ts';
import { sap } from './sap/index.ts';

type Message = Record<string, any>;
const OPEN = ['รอส่ง', 'SAP ไม่รับ'], CANCELLED = 'ยกเลิก';

async function lock(db: Db, id: number): Promise<Message> {
  const m = await db.one('select * from ams_outbox where message_id = $1 for update', [id]);
  if (!m) throw new AppError(404, 'outbox_unknown');
  return m;
}
const setStatus = async (db: Db, m: Message, to: string, by: string, text = m.last_error) => {
  await db.q('update ams_outbox set status = $2, last_error = $3 where message_id = $1', [m.message_id, to, text]);
  await audit(db, 'ams_outbox', String(m.message_id), 'status', m.status, to, by, now());
};

/** The cause is repaired. The message waits for the next round and has all its tries again. */
export const sendAgain = (db: Db, user: User, id: number) => db.tx(async t => {
  const m = await lock(t, id);
  if (m.status === 'รอส่ง') return;                   // pressed twice
  need(m.status === 'SAP ไม่รับ', 409, 'outbox_changed');
  await t.q('update ams_outbox set tries = 0, sent_at = null where message_id = $1', [id]);
  await setStatus(t, m, 'รอส่ง', user.userId);
});

/** SAP will never take this one, so a new message takes its place: with the day accounting has
 *  chosen, or with the same day when only the number was wrong. Newer messages of the same
 *  asset are made anew as well: they have to stay behind it, and the order is the order of
 *  the numbers. */
export const sendAnew = (db: Db, user: User, id: number, newDay?: string) => db.tx(async t => {
  const m = await lock(t, id);
  need(m.status === 'SAP ไม่รับ', 409, 'outbox_changed');
  const queue = await t.q(
    `select * from ams_outbox where (company_code, asset_no, sub_no) = ($1, $2, $3) and message_id >= $4 and status = any($5)
     order by message_id for update`, [m.company_code, m.asset_no, m.sub_no, id, OPEN]);
  if (newDay) await checkDay(t, newDay, queue);
  let first = 0;
  for (const old of queue) {
    const day = old === queue[0] && newDay || old.effective_on;
    const made = await t.one(
      `insert into ams_outbox (kind, company_code, asset_no, sub_no, effective_on, request_no, payload, conflict_id, created_at)
       select kind, company_code, asset_no, sub_no, $2, request_no, payload, conflict_id, $3 from ams_outbox where message_id = $1
       returning message_id`, [old.message_id, day, now().toISOString()]);
    first ||= made!.message_id;
    await setStatus(t, old, CANCELLED, user.userId, `ส่งใหม่เป็นรายการ ${made!.message_id}`);
  }
  return first;
});
async function checkDay(t: Db, day: string, [m, ...newer]: Message[]) {
  const company = await t.one(
    'select last_closed_year from ams_company where company_code = $1', [m.company_code]);
  const open = isDay(day) && Number(day.slice(0, 4)) > company!.last_closed_year;
  need(open && day <= today(), 422, 'outbox_day');
  // otherwise SAP would take the old place for the newest one,
  // and refuse the move that came after it
  need(newer.every(q => q.kind !== m.kind || day <= q.effective_on), 422, 'outbox_day_next');
}

/** The reason goes into the message, who pressed and when into the audit trail. */
export async function cancelMessage(db: Db, user: User, id: number, reason: string) {
  need(reason && reason.length <= 200, 422, 'outbox_reason');
  await askForLostAnswer(db, id);
  await db.tx(async t => {
    const m = await lock(t, id);
    if (m.status === CANCELLED) return;
    need(OPEN.includes(m.status), 409, 'outbox_changed');
    await setStatus(t, m, CANCELLED, user.userId, reason);
  });
}
/** Without an answer SAP may have done it. Then it is too late to cancel, and the queue has to say so. */
async function askForLostAnswer(db: Db, id: number) {
  const m = await db.one('select * from ams_outbox where message_id = $1', [id]);
  if (m?.status !== 'รอส่ง' || !m.last_error?.startsWith('no_answer')) return;
  need(m.last_error !== 'no_answer' || Date.parse(m.sent_at) < now().getTime() - UNDER_WAY, 409, 'outbox_sending');
  const done = await sap.changeResult(String(id)).catch(() => { throw new AppError(502, 'outbox_ask_sap'); });
  if (!done) return;
  await db.q(`update ams_outbox set status = 'ส่งแล้ว', last_error = null where message_id = $1`, [id]);
  throw new AppError(409, 'outbox_in_sap');
}
