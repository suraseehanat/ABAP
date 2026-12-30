// One reading from SAP is one row in ams_sync_log, also when it fails. Of each kind only one
// run may be open, except for single assets: many people may look at one at the same time.
import type { SyncRunRow } from '../../shared/types.ts';
import { now } from '../clock.ts';
import type { Db } from '../db.ts';
import { AppError } from '../http.ts';
import { SapError } from '../sap/index.ts';

export interface Run { runId: number; startedAt: string }
const HOUR = 3600_000;

/** Rows of ams_sync_log for the screens, the newest first. */
export async function findRuns(db: Db, where: string, params: unknown[], limit = 1): Promise<SyncRunRow[]> {
  const rows = await db.q<SyncRunRow>(
    `select run_id as "runId", started_at as "startedAt", finished_at as "finishedAt", mode, about,
            read_count as "readCount", changed_count as "changedCount", error, missing
     from ams_sync_log where ${where} order by run_id desc limit ${limit}`, params);
  return rows.map(r => ({ ...r, running: !r.finishedAt && now().getTime() - Date.parse(r.startedAt) < HOUR }));
}

type Mode = 'master' | 'posted' | 'single' | 'codes';
/** Starts a run, or refuses while one of the same kind is still
 *  working. One that has been open for an hour has crashed. */
export async function openRun(db: Db, mode: Mode, about: string | null = null): Promise<Run> {
  const at = now();
  await giveUp(db, 'mode = $2 and started_at < $3', [mode, new Date(at.getTime() - HOUR).toISOString()]);
  const run = await db.one<Run>(`insert into ams_sync_log (started_at, mode, about) values ($1, $2, $3)
                                 on conflict do nothing returning run_id as "runId", started_at as "startedAt"`,
    [at.toISOString(), mode, about]);
  if (!run) throw new AppError(409, 'sync_running');
  return run;
}

const giveUp = (db: Db, which: string, params: unknown[] = []) => db.q(
  `update ams_sync_log set finished_at = $1, error = 'sync_crashed' where finished_at is null and ${which}`,
  [now().toISOString(), ...params]);
/** When AMS starts, a run that is still open belongs to the program
 *  that was stopped: AMS runs only once (ops/ams.service). */
export const closeLeftOver = (db: Db) => giveUp(db, 'true');

/** The last statement of the transaction that writes the data:
 *  the data and the end of the run are stored together. */
export async function closeRun(t: Db, run: Run, read: number, changed: number) {
  const row = await t.one(`update ams_sync_log set finished_at = $2, read_count = $3, changed_count = $4
                           where run_id = $1 and finished_at is null returning run_id`,
    [run.runId, now().toISOString(), read, changed]);
  // it took more than an hour and was given up, so its data is old
  if (!row) throw new AppError(409, 'sync_crashed');
}

/** Does the work of a run. If it fails, the reason goes into the row and the copy stays as it was. */
export async function work(db: Db, run: Run, job: () => Promise<void>): Promise<SyncRunRow> {
  await job().catch(e => db.q(
    `update ams_sync_log set finished_at = $2, error = $3, missing = $4
     where run_id = $1 and finished_at is null`,
    [run.runId, now().toISOString(), reason(e), Array.isArray(e.detail) ? e.detail : null]));
  return (await findRuns(db, 'run_id = $1', [run.runId]))[0];
}
/** A code of shared/messages.ts, then what the experts need: "sap_unreachable: ECONNREFUSED ..." */
function reason(e: Error): string {
  if (e instanceof SapError) return `sap_${e.kind}: ${[e.id && `${e.id} ${e.no}`, e.message].filter(Boolean).join(' ')}`;
  if (e instanceof AppError) return e.detail ? `${e.code}: ${short(e.detail)}` : e.code;
  console.error(e);
  return `server: ${e.message}`;
}

/** A hundred names are too many for a line of the list. All of them stand in the column missing. */
const short = (detail: unknown) => !Array.isArray(detail) ? detail
  : detail.slice(0, 20).join(', ') + (detail.length > 20 ? ` และอีก ${detail.length - 20}` : '');

/** One company or one table: the names that SAP does not send any more, and how many there were. */
export interface Gone { names: string[]; of: number }
/** An answer in which many rows are missing at once, or all, is more likely wrong than true.
 *  The run stops, until the administrator has confirmed every single one. Each part is counted
 *  for itself: otherwise a small company could vanish behind a big one. */
export function stopIfGone(parts: Gone[], confirmed: string[], code: string) {
  const names = parts.filter(p => tooMany(p.names.length, p.of)).flatMap(p => p.names);
  if (names.some(n => !confirmed.includes(n))) throw new AppError(409, code, names);
}
const tooMany = (missing: number, before: number) =>
  (missing > 3 && missing > before * 0.05) || (missing > 0 && missing === before);
