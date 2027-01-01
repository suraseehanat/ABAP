// The round as the pages show it. Every number is worked out from the
// lines. Only the answers of a closed round are stored (count.ts, keepAnswers).
import type {
  CountFollow, CountResult, RoundArea, RoundMissing, RoundRow, RoundView,
} from '../shared/types.ts';
import { followList } from './count-follow.ts';
import type { Row } from './count-lines.ts';
import { headsOf } from './count-people.ts';
import { phonesAtWork } from './count-phone.ts';
import type { Db } from './db.ts';
import { AppError } from './http.ts';

const ROUND = `
  select r.*, p.name as plant_name, (select count(*) from ams_count_expected e where e.round_no = r.round_no) as expected
  from ams_count_round r join ams_ref_plant p using (plant)`;
const toRow = (r: Row): RoundRow => ({
  roundNo: r.round_no, plant: r.plant, plantName: r.plant_name, status: r.status,
  openedAt: r.opened_at, lockedAt: r.locked_at, closedAt: r.closed_at, expected: r.expected,
});
export const roundList = async (db: Db) => (await db.q(`${ROUND} order by r.opened_at desc`)).map(toRow);

export async function roundView(db: Db, no: string): Promise<RoundView> {
  const round = await db.one(`${ROUND} where round_no = $1`, [no]);
  if (!round) throw new AppError(404, 'round_unknown');
  round.areas = await db.q('select * from ams_count_area where round_no = $1 order by location', [no]);
  const phones = await phonesAtWork(db, no), areas = await areasOf(db, round, phones);
  // a closed round shows what stood here on its last day
  const follow: CountFollow[] = round.closed_follow ?? await followList(db, round);
  const totals = none();
  for (const a of areas) for (const k of RESULTS) totals[k] += a.totals[k];
  const missing: RoundMissing = {
    noResult: round.expected - totals['ตรง'] - totals['ผิดที่'] - totals['หาไม่เจอ'],
    open: follow.filter(f => !f.answer).length,
    unsigned: areas.filter(a => !a.signedBy).map(a => a.location), phones,
  };
  return { ...toRow(round), areas, totals, follow, missing, openRequests: await openRequests(db, round.plant) };
}

const RESULTS: CountResult[] = ['ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน'];
const none = (): Record<CountResult, number> => ({ 'ตรง': 0, 'ผิดที่': 0, 'หาไม่เจอ': 0, 'นอกทะเบียน': 0 });

/** One row per area. An item counts for the area where the
 *  list has it, a find for the area where it was seen. */
async function areasOf(db: Db, round: Row, phones: RoundMissing['phones']): Promise<RoundArea[]> {
  const no = round.round_no;
  const expected = await db.q('select location, count(*) as n from ams_count_expected where round_no = $1 group by 1', [no]);
  const results = await db.q(
    `select coalesce(e.location, l.found_location) as location, l.result, count(*) as n
     from ams_count_last l left join ams_count_expected e using (round_no, item_id)
     where l.round_no = $1 group by 1, 2`, [no]);
  const heads = await headsOf(db, no);
  const people = new Map((await db.q('select user_id, name from ams_user')).map(u => [u.user_id, u.name]));
  const places = await db.q('select location, name from ams_ref_location where plant = $1', [round.plant]);

  return round.areas.map((a: Row): RoundArea => {
    const here = (r: Row) => r.location === a.location;
    const totals = none();
    for (const r of results.filter(here)) totals[r.result as CountResult] = r.n;
    return {
      location: a.location, name: places.find(here)?.name ?? '',
      counters: a.counter, counterNames: a.counter.map((c: string) => people.get(c) ?? c),
      expected: expected.find(here)?.n ?? 0, counted: totals['ตรง'] + totals['ผิดที่'] + totals['หาไม่เจอ'], totals,
      finishedAt: a.finished_at, atWork: a.finished_at ? [] : phones.filter(here),
      signedBy: people.get(a.signed_by) ?? null, signedAt: a.signed_at, head: heads.get(a.location)?.name ?? null,
    };
  });
}

/** Moves that nobody has finished yet would come out as ผิดที่, so they should be cleared before the lock. */
async function openRequests(db: Db, plant: string): Promise<number> {
  const row = await db.one(
    `select count(distinct r.request_no) as n
     from ams_request r join ams_request_item x using (request_no) join ams_item i using (item_id)
     where r.status in ('รออนุมัติ', 'รอบัญชี') and i.plant = $1`, [plant]);
  return row!.n;
}
