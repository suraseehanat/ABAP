// Opening a round: which plant, which areas, and who counts in each of them.
import type { NewRound, User } from '../shared/types.ts';
import { has } from './auth.ts';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';
import { need } from './http.ts';

/** Opens a round for a plant. Until it starts, the same call
 *  with its number changes the areas and the counters. */
export const openRound = (db: Db, user: User, n: NewRound): Promise<string> => db.tx(async t => {
  need(has(user, 'บัญชีสินทรัพย์'), 403, 'no_right');
  // the lock on the plant lets two people who open at once pass one after the other
  need(await t.one('select 1 from ams_ref_plant where plant = $1 for update', [n.plant]), 422, 'plant_unknown');
  const open = await t.one(`select round_no, status from ams_count_round where plant = $1 and status <> 'ปิดแล้ว'`, [n.plant]);
  need(!open || (open.status === 'เตรียม' && open.round_no === n.roundNo), 409, 'round_open', { roundNo: open?.round_no });
  await checkAreas(t, n);

  const no = n.roundNo ?? await nextNumber(t);
  if (open) await t.q('delete from ams_count_area where round_no = $1', [no]);
  else await insertRound(t, user, no, n.plant);
  for (const a of n.areas) {
    await t.q('insert into ams_count_area (round_no, location, counter) values ($1, $2, $3)',
      [no, a.location, [...new Set(a.counters)]]);
  }
  return no;
});

async function insertRound(db: Db, user: User, no: string, plant: string) {
  const used = await db.one('select 1 from ams_count_round where round_no = $1', [no]);
  need(!used && /^[A-Z0-9-]{3,15}$/.test(no), 409, 'round_number');      // SAP has room for 15 characters
  await db.q('insert into ams_count_round (round_no, plant, opened_by, opened_at) values ($1, $2, $3, $4)',
    [no, plant, user.userId, now().toISOString()]);
}

async function checkAreas(db: Db, n: NewRound) {
  const places = (await db.q('select location from ams_ref_location where plant = $1', [n.plant])).map(p => p.location);
  const people = (await db.q('select user_id from ams_user where active')).map(p => p.user_id);
  const names = n.areas.map(a => a.location);
  need(names.length && new Set(names).size === names.length && names.every(l => places.includes(l)), 422, 'round_areas');
  need(n.areas.every(a => a.counters.length > 0), 422, 'area_no_counter');
  need(n.areas.flatMap(a => a.counters).every(c => people.includes(c)), 422, 'counter_unknown');
}

/** CR-2027-01, then CR-2027-02, whatever the plant. */
async function nextNumber(db: Db) {
  const start = `CR-${today().slice(0, 4)}-`;
  const last = await db.one('select max(round_no) as no from ams_count_round where round_no like $1', [start + '__']);
  return start + String(Number(last?.no?.slice(-2) ?? 0) + 1).padStart(2, '0');
}
