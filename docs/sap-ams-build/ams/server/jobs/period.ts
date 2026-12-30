// What is known about a confirmed period: its amounts for
// each asset class, what SAP has posted, and what comes next.
import { UNDER_CONSTRUCTION } from '../../shared/sap.ts';
import type { PeriodKey, PeriodLine, PeriodPage, PeriodStatus, PeriodView } from '../../shared/types.ts';
import { today } from '../clock.ts';
import type { Db } from '../db.ts';
import { shortName } from './copy.ts';
import { findRuns } from './runs.ts';

export const label = (p: PeriodKey) => `${String(p.period).padStart(2, '0')}/${p.year}`;
/** 02/2027 -> 2027-02-28: day 0 of the month after. The fiscal year is the calendar year. */
export const lastDay = (p: PeriodKey) => new Date(Date.UTC(p.year, p.period, 0)).toISOString().slice(0, 10);

type Head = Pick<PeriodView, 'area' | 'confirmedAt' | 'confirmedBy' | 'readAt' | 'publishedAt'>;
export async function periodView(db: Db, p: PeriodKey): Promise<PeriodView | null> {
  // the run comes first: once it says that it has ended, the amounts below are its amounts
  const [run = null] = await findRuns(db, `mode = 'posted' and about = $1`, [label(p)]);
  const head = await db.one<Head>(
    `select area, confirmed_at as "confirmedAt", published_at as "publishedAt",
            coalesce((select name from ams_user where user_id = confirmed_by), confirmed_by) as "confirmedBy",
            (select max(read_at) from ams_sap_asset a where a.company_code = p.company_code and a.area = p.area
                and a.value_type = 'posted' and a.value_date = $4) as "readAt"
     from ams_period p where company_code = $1 and fiscal_year = $2 and period = $3 limit 1`,
    [p.company, p.year, p.period, lastDay(p)]);
  if (!head) return null;
  const lines = await compareClasses(db, p, head.area);
  return {
    ...p, ...head, valueDate: lastDay(p), status: statusOf(head, lines), run, lines,
    withoutCosts: await restsOf(db, p, head.area),
  };
}
function statusOf({ confirmedAt, readAt, publishedAt }: Head, lines: PeriodLine[]): PeriodStatus {
  if (publishedAt && publishedAt >= confirmedAt) return 'เผยแพร่แล้ว';
  // also after confirming a second time
  if (!readAt || readAt < confirmedAt) return 'รออ่าน';
  return lines.some(l => Number(l.difference) !== 0) ? 'ยอดไม่ตรง' : 'รอเผยแพร่';
}
/** A class that only one side knows has to show up as a difference, so this is a full join. */
const compareClasses = (db: Db, p: PeriodKey, area: string) => db.q<PeriodLine>(
  `select asset_class as "assetClass", coalesce(assets, 0) as assets, coalesce(read, 0)::numeric(23,2) as read,
          coalesce(dep_amount, 0) as confirmed, (coalesce(read, 0) - coalesce(dep_amount, 0))::numeric(23,2) as difference
   from (select asset_class, dep_amount from ams_period where (company_code, area, fiscal_year, period) = ($1, $2, $3, $4)) said
   full join (select asset_class, sum(period_dep) as read,
                     count(*) filter (where apc <> 0 or nbv <> 0 or period_dep <> 0)::int as assets
              from ams_sap_asset where company_code = $1 and area = $2 and value_type = 'posted' and value_date = $5
              group by asset_class) posted using (asset_class)
   order by asset_class`, [p.company, area, p.year, p.period, lastDay(p)]);

/** Assets with a book value and no costs: a mistake in
 *  the ledger that no sum of depreciation shows. */
async function restsOf(db: Db, p: PeriodKey, area: string): Promise<string[]> {
  const rests = await db.q(
    `select asset_no, sub_no from ams_sap_asset
     where company_code = $1 and area = $2 and value_type = 'posted' and value_date = $3
       and apc = 0 and nbv <> 0 order by 1, 2`, [p.company, area, lastDay(p)]);
  return rests.map(r => shortName(r.asset_no, r.sub_no));
}

/** The last twelve months and one more, the period accounting
 *  has to confirm next, and the classes it has to confirm. */
export async function periodPage(db: Db): Promise<PeriodPage> {
  const company = (await db.one('select company_code from ams_company order by company_code limit 1'))!.company_code;
  const keys = await confirmed(db, company, 13), periods = [];
  for (const p of keys) periods.push((await periodView(db, p))!);
  // no depreciation while it is built
  const classes = await db.q(
    `select distinct asset_class from ams_sap_asset where company_code = $1 and value_type = 'plan'
        and asset_class <> $2 order by 1`, [company, UNDER_CONSTRUCTION]);
  return { periods, next: await nextPeriod(db, company), classes: classes.map(c => c.asset_class) };
}
const confirmed = (db: Db, company: string, limit: number) => db.q<PeriodKey>(
  `select distinct company_code as company, fiscal_year as year, period from ams_period
   where company_code = $1 order by year desc, period desc limit ${limit}`, [company]);

/** The month after the last confirmed one. A new AMS starts with the month its data begins with. */
export async function nextPeriod(db: Db, company: string): Promise<PeriodPage['next']> {
  const [last] = await confirmed(db, company, 1);
  const next = last ? following(last) : (await db.one<PeriodKey>(
    `select company_code as company, extract(year from started_on)::int as year, extract(month from started_on)::int as period
     from ams_company where company_code = $1`, [company]))!;
  return { ...next, from: lastDay(next), open: lastDay(next) <= today() };
}
const following = ({ company, year, period }: PeriodKey): PeriodKey =>
  period < 12 ? { company, year, period: period + 1 } : { company, year: year + 1, period: 1 };
