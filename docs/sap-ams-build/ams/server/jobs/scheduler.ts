// The clock of AMS. What has run stands in the database, so a restart neither forgets a run nor does it twice.
import { now, today } from '../clock.ts';
import type { Db } from '../db.ts';
import { AppError } from '../http.ts';
import { readCodes } from './codes.ts';
import { sendRound } from './sender.ts';
import { readAll } from './sync.ts';

const MINUTE = 60_000, QUARTER = 15 * MINUTE;
const quarter = () => Math.floor(now().getTime() / QUARTER);

/** The daily readings are due from 05:00 in Thailand until one has come to an end, also when AMS was off at 05:00. */
export async function due(db: Db, mode: 'master' | 'codes'): Promise<boolean> {
  const five = new Date(`${today()}T05:00:00+07:00`), anHourAgo = new Date(now().getTime() - 60 * MINUTE).toISOString();
  if (now() < five) return false;
  const last = await db.one(
    `select started_at, error from ams_sync_log where mode = $1 and started_at >= $2 and finished_at is not null
     order by run_id desc limit 1`, [mode, five.toISOString()]);
  // SAP was not there: ask again an hour later. Every other failure needs a person first.
  return !last || (String(last.error).startsWith('sap_unreachable') && last.started_at < anHourAgo);
}

/** Looks once at the clock and does what is due, one job after the other. sent: the quarter of an hour of the last sending. */
export async function tick(db: Db, sent: number): Promise<number> {
  if (await due(db, 'master')) await quietly(() => readAll(db));
  if (await due(db, 'codes')) await quietly(() => readCodes(db));
  if (quarter() === sent) return sent;
  await quietly(() => sendRound(db));
  return quarter();
}
/** A job writes its own failure down. Here only the clock must go on. */
async function quietly(job: () => Promise<unknown>) {
  try { await job(); } catch (e) { if (!(e instanceof AppError)) console.error(e); }      // AppError: a run is still open
}

/** Looks at the clock every minute. While a tick is still working the next one is left out. Gives back how to stop it. */
export function start(db: Db): () => void {
  let sent = quarter(), busy = false;
  const look = async () => {
    if (busy) return;
    busy = true;
    try { sent = await tick(db, sent); } catch (e) { console.error(e); } finally { busy = false; }
  };
  look();
  const timer = setInterval(look, MINUTE);
  return () => clearInterval(timer);
}
