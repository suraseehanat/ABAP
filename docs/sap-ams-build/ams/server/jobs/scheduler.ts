// The clock of AMS. What has run stands in the database,
// so a restart neither forgets a run nor does it twice.
import { now, today } from '../clock.ts';
import type { Db } from '../db.ts';
import { AppError } from '../http.ts';
import { MINUTE, QUARTER } from '../outbox-rules.ts';
import { readCodes } from './codes.ts';
import { closeLeftOver } from './runs.ts';
import { sendRound } from './sender.ts';
import { readAll } from './sync.ts';

// when start() was called. Whatever was wrong with the login before may be repaired now
let programStart = '';

/** The daily readings are due from 05:00 in Thailand until
 *  one has come to an end, also when AMS was off at 05:00. */
export async function due(db: Db, mode: 'master' | 'codes'): Promise<boolean> {
  const five = new Date(`${today()}T05:00:00+07:00`), anHourAgo = new Date(now().getTime() - 60 * MINUTE).toISOString();
  if (now() < five) return false;
  const last = await db.one(
    `select started_at, error from ams_sync_log where mode = $1 and started_at >= $2 and finished_at is not null
        and error is distinct from 'sync_crashed' order by run_id desc limit 1`, [mode, five.toISOString()]);
  // SAP was not there: ask again an hour later. SAP did not let AMS in: ask again after the
  // next start, never before, or SAP would lock the user. Every other failure needs a person first.
  const why = String(last?.error);
  return !last || (why.startsWith('sap_unreachable') && last.started_at < anHourAgo)
    || (why.startsWith('sap_login') && last.started_at < programStart);
}

/** Has nobody looked into the queue since the last quarter of an hour began? */
async function sendingIsDue(db: Db): Promise<boolean> {
  const { at: last } = (await db.one('select max(started_at) as at from ams_send_round'))!;
  return !last || Math.floor(Date.parse(last) / QUARTER) < Math.floor(now().getTime() / QUARTER);
}

/** Looks once at the clock and does what is due, one job after the other. */
export async function tick(db: Db): Promise<void> {
  if (await due(db, 'master')) await quietly(() => readAll(db));
  if (await due(db, 'codes')) await quietly(() => readCodes(db));
  if (await sendingIsDue(db)) await quietly(() => sendRound(db));
}
/** A job writes its own failure down. Here only the clock must go on. */
async function quietly(job: () => Promise<unknown>) {
  // AppError: a run is still open
  try { await job(); } catch (e) { if (!(e instanceof AppError)) console.error(e); }
}

/** Looks at the clock every minute. While a tick is still working
 *  the next one is left out. Gives back how to stop it. */
export function start(db: Db): () => void {
  programStart = now().toISOString();
  let busy = false;
  const look = async (first = false) => {
    if (busy) return;
    busy = true;
    try {
      if (first) await closeLeftOver(db);
      await tick(db);
    } catch (e) { console.error(e); } finally { busy = false; }
  };
  look(true);
  const timer = setInterval(look, MINUTE);
  return () => clearInterval(timer);
}
