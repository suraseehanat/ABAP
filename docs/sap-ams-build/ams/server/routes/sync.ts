// What was read from SAP and what has changed there. Reading
// the whole company again is for the administrator only.
import { isDay } from '../../shared/day.ts';
import { EVENT_KINDS, type SapEventList, type SyncPage } from '../../shared/types.ts';
import { has } from '../auth.ts';
import { today } from '../clock.ts';
import { AppError, need, type Ctx, type Route } from '../http.ts';
import { itemRow, maySee } from '../items.ts';
import { readCodeTables } from '../jobs/codes.ts';
import { overdue, staleSince } from '../jobs/remind.ts';
import { findRuns, openRun } from '../jobs/runs.ts';
import { readOne, readRegister } from '../jobs/sync.ts';

const READERS = ['ผู้ดูแลระบบ AMS', 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'] as const;
const PAGE = 50;

/** The newest runs. The readings of single assets are many, so they come only when somebody asks for them. */
async function runs(c: Ctx): Promise<SyncPage> {
  const single = c.query.get('single') === '1';
  const last = await c.db.one(`select max(started_at) as at from ams_sync_log
                               where mode = 'master' and finished_at is not null and error is null`);
  return {
    runs: await findRuns(c.db, `(mode = 'single') = $1`, [single], PAGE),
    lastGood: last!.at, stale: !last!.at || last!.at < staleSince(), overdue: await overdue(c.db),
  };
}
/** Reading a company takes longer than a browser waits, so
 *  this only starts the run. The page asks how it goes on. */
async function readNow({ db, body }: Ctx) {
  const codes = body.what === 'codes', run = await openRun(db, codes ? 'codes' : 'master');
  // the names that stood in the dialog when the administrator said yes
  const missingIsTrue = Array.isArray(body.missingIsTrue) ? body.missingIsTrue.map(String) : [];
  (codes ? readCodeTables : readRegister)(db, run, missingIsTrue).catch(console.error);
  return { runId: run.runId };
}

async function refresh(c: Ctx) {
  const r = await itemRow(c.db, c.params.id);
  if (!r) throw new AppError(404, 'item_not_found');
  need(maySee(r, c.user), 403, 'item_hidden');
  need(r.asset_no && r.status !== 'ตัดออกแล้ว', 409, 'sync_no_number');
  await readOne(c.db, { companyCode: r.company_code, assetNo: r.asset_no, subNo: r.sub_no });
}

const NUMBER = '(e.company_code, e.asset_no, e.sub_no)';
/** Events of the runs between two days, the newest first. The days are those of Thailand. */
async function events(c: Ctx): Promise<SapEventList> {
  const day = (name: string, otherwise: string) => { const v = c.query.get(name); return isDay(v) ? v : otherwise; };
  const from = day('from', '2000-01-01'), to = day('to', today());
  const kind = EVENT_KINDS.find(k => k === c.query.get('kind')) ?? null;
  const page = Math.max(1, Math.trunc(Number(c.query.get('page'))) || 1);
  const chosen = `from ams_sap_event e join ams_sync_log r using (run_id)
    where (started_at at time zone 'Asia/Bangkok')::date between $1 and $2 and ($3::varchar is null or kind = $3)`;
  const found = await c.db.q(
    `select event_id as "eventId", started_at as "foundAt",
            e.company_code as "companyCode", e.asset_no as "assetNo", e.sub_no as "subNo",
            kind, field, old_value as "from", new_value as "to", event_date as "eventDate", amount,
            s.description, s.deactivation_date is not null as gone, l.items, l.item_id as "itemId"
     from (select e.*, r.started_at ${chosen} order by event_id desc limit ${PAGE} offset $4) e
     cross join lateral (select description, deactivation_date from ams_sap_asset a
                         where (a.company_code, a.asset_no, a.sub_no) = ${NUMBER} order by read_at desc limit 1) s
     cross join lateral (select count(*)::int as items, case when count(*) = 1 then min(item_id) end as item_id
                         from ams_sap_link x
                         where (x.company_code, x.asset_no, x.sub_no) = ${NUMBER} and x.valid_to is null) l
     order by event_id desc`, [from, to, kind, (page - 1) * PAGE]);
  const { total } = (await c.db.one(`select count(*)::int as total ${chosen}`, [from, to, kind]))!;
  const money = has(c.user, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ');
  return { events: money ? found as any : found.map(withoutAmounts), total, pageSize: PAGE };
}
/** The administrator of AMS sees that something happened,
 *  not for how much. An amount can stand in three places. */
const withoutAmounts = ({ amount, ...e }: Record<string, any>) =>
  e.field === 'apc' || e.field === 'nbv' ? { ...e, from: null, to: null } as any : e as any;

export const routes: Route[] = [
  { method: 'GET', path: '/api/sync', who: [...READERS], run: runs },
  { method: 'POST', path: '/api/sync', who: ['ผู้ดูแลระบบ AMS'], run: readNow },
  { method: 'GET', path: '/api/events', who: [...READERS], run: events },
  { method: 'POST', path: '/api/items/:id/refresh', who: 'login', run: refresh },
];
