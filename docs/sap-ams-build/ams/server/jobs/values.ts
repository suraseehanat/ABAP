// Posted values change once a month: accounting confirms a period with its amounts, AMS reads the same
// period from SAP, compares, and accounting publishes. Until then the other screens keep the period before.
import type { PeriodKey, SyncRunRow, User } from '../../shared/types.ts';
import { now, today } from '../clock.ts';
import { audit, type Db } from '../db.ts';
import { AppError, need } from '../http.ts';
import { sap, SapError, type PostedRow } from '../sap/index.ts';
import { HEAD, lockCopy, nameOf, shortName, writeCopy, type CopyRow } from './copy.ts';
import { label, lastDay, periodView } from './period.ts';
import { closeRun, openRun, work, type Run } from './runs.ts';

const PERIOD = 'company_code = $1 and fiscal_year = $2 and period = $3';
const keys = (p: PeriodKey) => [p.company, p.year, p.period];

/** Accounting says: the run is complete, and these are its
 *  amounts by asset class. Confirming again replaces them. */
export const confirmPeriod = (db: Db, user: User, p: PeriodKey, amounts: Record<string, string>) => db.tx(async t => {
  // the lock makes two people take turns: the second one replaces what the first one has confirmed
  const company = await t.one(
    'select main_area, started_on from ams_company where company_code = $1 for no key update', [p.company]);
  need(company && Number.isInteger(p.year) && p.period >= 1 && p.period <= 12, 400, 'period_unknown');
  const end = lastDay(p);
  need(end <= today(), 409, 'period_not_over');
  need(end >= company!.started_on, 409, 'period_too_old');
  const lines = Object.entries(amounts);
  need(lines.length && lines.every(([c, a]) => /^\d{8}$/.test(c) && /^-?\d{1,15}(\.\d{1,2})?$/.test(a)), 400, 'period_amounts');

  // published_at stays until the new values are here: if SAP
  // does not answer now, the screens keep what they show
  const before = await t.q(`delete from ams_period where ${PERIOD} returning asset_class, dep_amount, published_at`, keys(p));
  const at = now(), row = [p.company, company!.main_area, p.year, p.period], by = [user.userId, at.toISOString()];
  for (const [assetClass, amount] of lines)
    await t.q('insert into ams_period values ($1, $2, $3, $4, $5, $6, $7, $8, $9)',
      [...row, assetClass, amount, ...by, before[0]?.published_at ?? null]);
  for (const { asset_class: c, dep_amount: old } of before)
    if (Number(old) !== Number(amounts[c]))
      await audit(t, 'ams_period', `${p.company} ${label(p)} ${c}`, 'dep_amount', old, amounts[c], user.userId, at);
});

export const readPosted = async (db: Db, p: PeriodKey) => readPeriod(db, await openRun(db, 'posted', label(p)), p);

/** Reads the whole period and puts it in the place of what
 *  was there. The period is hidden until it is published. */
export const readPeriod = (db: Db, run: Run, p: PeriodKey): Promise<SyncRunRow> => work(db, run, async () => {
  const confirmed = await db.one(`select area from ams_period where ${PERIOD}`, keys(p));
  if (!confirmed) throw new AppError(409, 'period_not_confirmed');
  const values = await sap.values(p.company, confirmed.area, p.year, p.period);
  if (!values.length) throw new AppError(409, 'period_empty', label(p));
  // the register once more, so that the quantity and the amounts are of the same hour
  const register = new Map((await sap.assets(p.company, today())).map(a => [nameOf(a), a]));
  const rows = values.map(v => postedRow(v, register.get(nameOf(v)), run));
  await db.tx(async t => {
    await lockCopy(t);
    // an asset that is not in the answer any more has no value in this period: its old row becomes zero
    await t.q(`update ams_sap_asset set apc = 0, nbv = 0, period_dep = 0, read_at = $4
               where company_code = $1 and area = $2 and value_date = $3 and value_type = 'posted'`,
      [p.company, confirmed.area, lastDay(p), run.startedAt]);
    await writeCopy(t, rows);
    await t.q(`update ams_period set published_at = null where ${PERIOD}`, keys(p));
    await closeRun(t, run, rows.length, rows.length);
  });
});

function postedRow(v: PostedRow, asset: CopyRow | undefined, run: Run): CopyRow {
  if (!asset) throw new AppError(409, 'sync_incomplete', nameOf(v));
  // the usual reason: the year was not carried forward, so period 000 with the costs is missing.
  // The depreciation of the period is right all the same, and nothing else would notice it
  if (satang(v.nbv) < 0 || satang(v.apc) < 0)
    throw new AppError(409, 'period_negative', shortName(v.asset_no, v.sub_no));
  // costs less depreciation can be more than the book value, because of an impairment, but never less
  if (satang(v.apc) - satang(v.accum_depr) < satang(v.nbv))
    throw new SapError('service', `the amounts of ${nameOf(v)} do not fit together`);
  return { ...Object.fromEntries(HEAD.map(f => [f, asset[f]])), ...v, value_type: 'posted', read_at: run.startedAt };
}
// whole numbers: 0.3 - 0.1 is not 0.2 for a computer
const satang = (amount: string) => Number(amount.replace('.', ''));

/** From now on every screen shows this period. Pressing twice changes nothing. */
export const publishPeriod = (db: Db, p: PeriodKey) => db.tx(async t => {
  await t.q(`select 1 from ams_period where ${PERIOD} for update`, keys(p));
  const view = await periodView(t, p);
  need(view, 404, 'period_not_confirmed');
  need(view!.status !== 'รออ่าน', 409, 'period_not_read');
  need(view!.status !== 'ยอดไม่ตรง', 409, 'period_differs');
  await t.q(`update ams_period set published_at = $4 where ${PERIOD} and published_at is null`,
    [...keys(p), now().toISOString()]);
});
