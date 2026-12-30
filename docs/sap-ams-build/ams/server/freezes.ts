// Times in which nothing is sent: accounting runs depreciation or closes a year, or SAP does not let AMS in.
// A freeze ends when a person says so, never by the clock: the closing of a year can take longer than planned.
import { FREEZE_REASONS, type Freeze, type User } from '../shared/types.ts';
import { now } from './clock.ts';
import { audit, type Db } from './db.ts';
import { AppError, need } from './http.ts';

/** Open and planned freezes, then the last ones that are over. closes: the year accounting may be closing now. */
export const listFreezes = (db: Db) => db.q<Freeze>(
  `select freeze_id as "freezeId", company_code as "companyCode", reason, starts_at as "startsAt", released_at as "releasedAt",
          coalesce((select name from ams_user where user_id = released_by), released_by) as "releasedBy",
          released_at is null and starts_at <= $1 as active,
          case when reason = 'ปิดปี' then last_closed_year + 1 end as closes
   from ams_freeze join ams_company using (company_code)
   order by released_at is null desc, coalesce(released_at, starts_at) desc limit 10`, [now().toISOString()]);

export const addFreeze = (db: Db, reason: string, startsAt: string | null) => db.tx(async t => {
  need((FREEZE_REASONS as readonly string[]).includes(reason), 422, 'freeze_reason');
  need(!startsAt || !isNaN(Date.parse(startsAt)), 422, 'freeze_start');
  await t.q('select 1 from ams_company for no key update');          // two people take turns, the second one finds the first
  need(!await t.one('select 1 from ams_freeze where reason = $1 and released_at is null', [reason]), 409, 'freeze_open');
  await freeze(t, reason, startsAt ?? now().toISOString());
});
/** Also used by the sender itself, when SAP refuses the user of AMS. */
export const freeze = (db: Db, reason: string, startsAt = now().toISOString()) => db.q(
  'insert into ams_freeze (company_code, reason, starts_at) select company_code, $1, $2 from ams_company', [reason, startsAt]);

/** closedYear: accounting has said that this year is closed now. From then on no move into it is sent. */
export const releaseFreeze = (db: Db, user: User, id: number, closedYear?: number) => db.tx(async t => {
  const f = await t.one(
    'select * from ams_freeze join ams_company using (company_code) where freeze_id = $1 for update', [id]);
  if (!f) throw new AppError(404, 'freeze_unknown');
  if (f.released_at) return;                          // pressed twice, or a colleague was faster
  await t.q('update ams_freeze set released_at = $2, released_by = $3 where freeze_id = $1',
    [id, now().toISOString(), user.userId]);
  if (closedYear === undefined) return;
  need(closedYear === f.last_closed_year + 1, 422, 'freeze_year');
  await t.q('update ams_company set last_closed_year = $2 where company_code = $1', [f.company_code, closedYear]);
  await audit(t, 'ams_company', f.company_code, 'last_closed_year', f.last_closed_year, closedYear, user.userId, now());
});
