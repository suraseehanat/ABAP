// What has waited too long, and which role has to do it: the list on the page of the
// readings, for the one who asks around. It is worked out when somebody looks at it, so
// nothing is reminded twice and nothing is left over. AMS sends no mail: people find
// their own work on the first page (server/todo.ts), and the limits there are the same.
import type { Overdue } from '../../shared/types.ts';
import { now, today } from '../clock.ts';
import type { Db } from '../db.ts';
import { label, nextPeriod } from './period.ts';

const DAY = 24 * 3600_000;
// so long a request or a conflict may wait for its next step
export const LATE_DAYS = 3;
/** The newest reading of each kind, when it has failed. */
export const FAILED_RUNS = `
  select started_at as since from (select distinct on (mode) started_at, error from ams_sync_log
    where finished_at is not null and mode <> 'single' order by mode, run_id desc) newest where error is not null`;
/** SAP is read once a day. Two hours more are room for a long run. */
export const staleSince = () => new Date(now().getTime() - 26 * 3600_000).toISOString();

/** Each sql gives one row per thing that waits: since when, or null
 *  when it needs no waiting time. days: how long is normal. */
type Question = Omit<Overdue, 'count' | 'since'> & { days: number; sql: string };
/** Codes that the page of the codes offers to open. */
const newCode = (table: string) =>
  `select null::timestamptz as since from ${table} where status = 'ใหม่ รอเปิดใช้'`;
const QUESTIONS: Question[] = [
  { title: 'รอบอ่าน SAP ครั้งล่าสุดไม่สำเร็จ', who: 'ผู้ดูแลระบบ AMS', path: '/sap/sync', days: 0, sql: FAILED_RUNS },
  { title: 'โรงงานใหม่จาก SAP รอเปิดใช้', who: 'ผู้ดูแลระบบ AMS', path: '/codes', days: 0,
    sql: newCode('ams_ref_plant') },
  { title: 'ที่ตั้งใหม่จาก SAP รอเปิดใช้', who: 'ผู้ดูแลระบบ AMS', path: '/codes', days: 0,
    sql: newCode('ams_ref_location') },
  { title: 'Cost center ใหม่จาก SAP รอเปิดใช้', who: 'ผู้ดูแลระบบ AMS', path: '/codes', days: 0,
    // the page shows it from its first day on. $1 is now, because days is 0
    sql: newCode('ams_ref_cost_center')
      + ` and ($1::timestamptz at time zone 'Asia/Bangkok')::date between valid_from and valid_to` },
  { title: 'ทะเบียนใน SAP ที่ยังไม่มีของใน AMS', who: 'บัญชีสินทรัพย์', path: '/sap/events?kind=ทะเบียนใหม่', days: LATE_DAYS,
    sql: `select min(started_at) as since
          from ams_sap_event e join ams_sync_log using (run_id)
          join lateral (select * from ams_sap_asset s where value_type = 'plan'
                          and (s.company_code, s.asset_no, s.sub_no) = (e.company_code, e.asset_no, e.sub_no)
                        order by value_date desc limit 1) asset on true
          where kind = 'ทะเบียนใหม่' and first_acq_date is not null and deactivation_date is null
            and not exists (select 1 from ams_sap_link l where l.valid_to is null
                              and (l.company_code, l.asset_no, l.sub_no) = (e.company_code, e.asset_no, e.sub_no))
          group by e.company_code, e.asset_no, e.sub_no` },
  { title: 'คำขอที่หัวหน้าแผนกยังไม่ตอบ', who: 'หัวหน้าแผนก', path: '/approvals', days: LATE_DAYS,
    sql: `select requested_on::timestamptz as since from ams_request where status = 'รออนุมัติ' and approved_by is null` },
  { title: 'ของที่ปลายทางยังไม่กดรับ', who: 'ผู้ดูแลพื้นที่', path: '/receipts', days: LATE_DAYS,
    sql: `select approved_on::timestamptz as since from ams_request where status = 'รออนุมัติ' and approved_by is not null` },
  { title: 'คำขอที่รอลงบัญชีใน SAP', who: 'บัญชีสินทรัพย์', path: '/requests', days: LATE_DAYS,
    sql: `select coalesce(approved_on, requested_on)::timestamptz as since from ams_request where status = 'รอบัญชี'` },
  { title: 'ที่ตั้งหรือป้ายไม่ตรงกับ SAP', who: 'ผู้ดูแลพื้นที่', path: '/conflicts', days: LATE_DAYS,
    sql: `select found_at as since from ams_conflict where status <> 'ปิดแล้ว' and decision is null and field <> 'holder_no'` },
  { title: 'ผู้ถือครองไม่ตรงกับ SAP', who: 'หัวหน้าแผนก', path: '/conflicts', days: LATE_DAYS,
    sql: `select found_at as since from ams_conflict where status <> 'ปิดแล้ว' and decision is null and field = 'holder_no'` },
];

export async function overdue(db: Db): Promise<Overdue[]> {
  const found: Overdue[] = [];
  for (const { sql, days, ...what } of QUESTIONS) {
    const row = await db.one<{ count: number; since: string | null }>(
      `select count(*)::int as count, min(since) as since from (${sql}) waiting where since is null or since <= $1`,
      [new Date(now().getTime() - days * DAY).toISOString()]);
    if (row!.count) found.push({ ...what, ...row! });
  }
  return [...found, ...await latePeriods(db)];
}

/** Accounting closes a month in its first five working
 *  days. Nobody else can say that a period is complete. */
async function latePeriods(db: Db): Promise<Overdue[]> {
  const late: Overdue[] = [];
  for (const { company_code } of await db.q('select company_code from ams_company order by company_code')) {
    const next = await nextPeriod(db, company_code), due = workingDay(next.from, 5);
    if (today() > due) late.push({
      title: `ยังไม่ได้ยืนยันงวด ${label(next)}`, who: 'บัญชีสินทรัพย์', path: '/sap/values',
      count: 1, since: `${due}T00:00:00+07:00`,
    });
  }
  return late;
}
/** The nth working day after a day. Public holidays are not
 *  known here, so the reminder may come a day or two early. */
export function workingDay(after: string, n: number): string {
  const d = new Date(after);
  while (n > 0) {
    d.setUTCDate(d.getUTCDate() + 1);
    if (d.getUTCDay() % 6) n--;                       // 0 is Sunday, 6 is Saturday
  }
  return d.toISOString().slice(0, 10);
}
