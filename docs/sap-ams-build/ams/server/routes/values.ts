// Posted values by period. Accounting confirms, reads and publishes, the auditor may look.
import type { PeriodKey } from '../../shared/types.ts';
import { need, type Ctx, type Route } from '../http.ts';
import { label, periodPage } from '../jobs/period.ts';
import { openRun } from '../jobs/runs.ts';
import { confirmPeriod, publishPeriod, readPeriod } from '../jobs/values.ts';

function keyOf({ body }: Ctx): PeriodKey {
  const p = { company: String(body.company), year: Number(body.year), period: Number(body.period) };
  need(Number.isInteger(p.year) && Number.isInteger(p.period), 400, 'period_unknown');
  return p;
}

/** With amounts: confirm the period, then read it. Without: only
 *  read it again. The page asks how the reading goes on. */
async function confirm(c: Ctx) {
  const p = keyOf(c);
  if (c.body.amounts) await confirmPeriod(c.db, c.user, p, c.body.amounts);
  const run = await openRun(c.db, 'posted', label(p));
  readPeriod(c.db, run, p).catch(console.error);
  return { runId: run.runId };
}

export const routes: Route[] = [
  { method: 'GET', path: '/api/periods', who: ['บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'], run: c => periodPage(c.db) },
  { method: 'POST', path: '/api/periods', who: ['บัญชีสินทรัพย์'], run: confirm },
  { method: 'POST', path: '/api/periods/publish', who: ['บัญชีสินทรัพย์'], run: c => publishPeriod(c.db, keyOf(c)) },
];
