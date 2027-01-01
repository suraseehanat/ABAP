// Reads the register from SAP, compares it with the copy field by field, then writes over the copy.
import type { AssetKey, SyncRunRow } from '../../shared/types.ts';
import { today } from '../clock.ts';
import { compareWithItems } from '../conflicts.ts';
import type { Db } from '../db.ts';
import { AppError } from '../http.ts';
import { sap } from '../sap/index.ts';
import { changes, lost, type Change } from './changes.ts';
import { lastPlans, lockCopy, nameOf, shortName, writeCopy, type CopyRow } from './copy.ts';
import { closeRun, openRun, stopIfGone, work, type Run } from './runs.ts';

/** The daily run over all companies. It never throws for a failed
 *  reading: the row it gives back says what went wrong. */
export const readAll = async (db: Db, missingIsTrue: string[] = []) =>
  readRegister(db, await openRun(db, 'master'), missingIsTrue);

/** missingIsTrue: the assets the administrator has seen in the list of the last
 *  run, and the SAP team says that they are really gone. */
export const readRegister = (
  db: Db, run: Run, missingIsTrue: string[] = [],
): Promise<SyncRunRow> => work(db, run, async () => {
  const rows: CopyRow[] = [];
  for (const c of await db.q('select company_code, main_area from ams_company order by company_code'))
    for (const asset of await sap.assets(c.company_code, today())) rows.push({ ...asset, area: c.main_area });
  await db.tx(async t => {
    await lockCopy(t);
    const before = await lastPlans(t), missing = await missingIn(t, run, before, rows);
    stopIfGone(missing.byCompany, missingIsTrue, 'sync_gone');
    await store(t, run, before, rows, missing.gone.map(lost));
  });
});

/** One asset, because somebody looks at it now. Compared and written
 *  down like the daily run, or the morning would miss it. */
export async function readOne(db: Db, key: AssetKey): Promise<void> {
  const run = await openRun(db, 'single', shortName(key.assetNo, key.subNo));
  const { error } = await work(db, run, async () => {
    const area = (await db.one('select main_area from ams_company where company_code = $1', [key.companyCode]))!.main_area;
    const row = { ...await sap.asset(key, today()), area };
    await db.tx(async t => {
      await lockCopy(t);
      await store(t, run, await lastPlans(t, key.assetNo), [row], []);
    });
  });
  if (error) throw new AppError(502, error.split(':')[0]);
}

/** Writes the events, the new copy, the conflicts and the
 *  end of the run. rows still say what SAP answered. */
async function store(t: Db, run: Run, before: Map<string, CopyRow>, rows: CopyRow[], gone: Change[]) {
  // Somebody may have read one asset again while this run
  // was waiting for SAP. That answer is newer, so it stays.
  const mine = rows.filter(r => !(before.get(nameOf(r))?.read_at > run.startedAt));
  const events = [...mine.flatMap(r => changes(before.get(nameOf(r)), r)), ...gone];
  await writeCopy(t, mine.map(r => ({ ...r, value_type: 'plan', read_at: run.startedAt })));
  await t.q(
    `insert into ams_sap_event (company_code, asset_no, sub_no, kind, field, old_value, new_value,
                                event_date, amount, run_id)
     select company_code, asset_no, sub_no, kind, field, old_value, new_value, event_date, amount, $2
     from jsonb_populate_recordset(null::ams_sap_event, $1::jsonb)`, [JSON.stringify(events), run.runId]);
  await compareWithItems(t, run.runId);
  await closeRun(t, run, rows.length, new Set(events.map(nameOf)).size);
}

/** Assets the last good run still had and this one has not. What was missing before is not reported again. */
async function missingIn(t: Db, run: Run, before: Map<string, CopyRow>, rows: CopyRow[]) {
  const last = (await t.one(`select max(started_at) as at from ams_sync_log
                             where mode = 'master' and finished_at is not null and error is null`))!.at;
  const known = [...before.values()].filter(r => last && r.read_at >= last && r.read_at <= run.startedAt);
  const here = new Set(rows.map(nameOf)), gone = known.filter(r => !here.has(nameOf(r)));
  const companies = [...new Set(known.map(r => r.company_code))];
  // two companies can use the same number
  const name = (r: CopyRow) =>
    (companies.length > 1 ? `${r.company_code} ` : '') + shortName(r.asset_no, r.sub_no);
  const byCompany = companies.map(c => ({
    names: gone.filter(r => r.company_code === c).map(name),
    of: known.filter(r => r.company_code === c).length,
  }));
  return { gone, byCompany };
}
