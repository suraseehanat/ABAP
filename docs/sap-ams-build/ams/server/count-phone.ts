// The phones: what they take along, and what they still hold. The list has no amounts in it.
import type { CountList, HeldItem, MyCount, MyRound, PhoneAtWork, PhoneReport, User } from '../shared/types.ts';
import { looksAfter } from './auth.ts';
import { now } from './clock.ts';
import { areaOf, isId, lockRound, type Row } from './count-lines.ts';
import type { Db } from './db.ts';
import { AppError, need } from './http.ts';

/** A counter works in the areas he was given. In the follow-up the keeper looks again in his own area. */
const mine = (u: User, round: Row, a: Row): boolean =>
  a.counter.includes(u.userId) || (round.status === 'ตามของ' && looksAfter(u, { plant: round.plant, location: a.location }));

export async function myCount(db: Db, user: User): Promise<MyCount> {
  const areas = await db.q(
    `select a.*, r.plant, r.status, p.name as plant_name, l.name
     from ams_count_area a join ams_count_round r using (round_no)
     join ams_ref_plant p using (plant) join ams_ref_location l using (plant, location)
     where r.status in ('กำลังนับ', 'ตามของ') order by round_no, location`);
  const rounds = new Map<string, MyRound>();
  for (const a of areas.filter(a => mine(user, a, a))) {
    const round: MyRound = rounds.get(a.round_no)
      ?? { roundNo: a.round_no, plantName: a.plant_name, status: a.status, areas: [] };
    round.areas.push({ location: a.location, name: a.name, finishedAt: a.finished_at });
    rounds.set(a.round_no, round);
  }
  return { rounds: [...rounds.values()], held: await heldItems(db, user) };
}

/** Items nobody saw, asked from the person who holds them: they may be at a customer or at home. */
const heldItems = (db: Db, user: User) => db.q<HeldItem>(
  `select l.line_id as "lineId", l.round_no as "roundNo", i.name, i.tag_no as "tagNo", i.serial_no as "serialNo",
          (select count(*) from ams_file f where f.line_id = l.line_id) as photos
   from ams_count_last l join ams_count_expected e using (round_no, item_id)
   join ams_count_round r using (round_no) join ams_item i using (item_id)
   where r.status = 'ตามของ' and l.result = 'หาไม่เจอ' and e.holder_no = $1 order by i.item_id`, [user.employeeNo]);

/** The locked list of the whole round. With one area only, the phone could not say what a misplaced machine is. */
export async function phoneList(db: Db, user: User, no: string): Promise<CountList> {
  const round = await db.one('select * from ams_count_round where round_no = $1', [no]);
  if (!round) throw new AppError(404, 'round_unknown');
  need(round.status !== 'เตรียม', 409, 'round_not_started');
  need(round.status !== 'ปิดแล้ว', 409, 'round_closed');
  const areas = await db.q(
    `select a.*, l.name,
            array(select room from ams_room m where (m.plant, m.location) = (l.plant, l.location) order by room) as rooms
     from ams_count_area a join ams_ref_location l using (location)
     where a.round_no = $1 and l.plant = $2 order by location`, [no, round.plant]);
  need(areas.some(a => mine(user, round, a)), 403, 'not_counter');
  return {
    roundNo: no, plant: round.plant, status: round.status, lockedAt: round.locked_at, serverTime: now().toISOString(),
    areas: areas.map(a => ({
      location: a.location, name: a.name, rooms: a.rooms, mine: mine(user, round, a), finishedAt: a.finished_at,
    })),
    items: await db.q(
      `select e.item_id as "itemId", i.tag_no as "tagNo", i.name, i.serial_no as "serialNo", e.location, e.room,
              e.holder_no as "holderNo", e.item_status as "itemStatus", e.room_matters as "roomMatters",
              exists (select 1 from ams_count_line l
                      where (l.round_no, l.item_id) = (e.round_no, e.item_id) and l.result <> 'หาไม่เจอ') as seen
       from ams_count_expected e join ams_item i using (item_id) where e.round_no = $1 order by e.item_id`, [no]),
    finds: await db.q(
      `select line_id as "lineId", note, found_location as location, found_room as room from ams_count_last
       where round_no = $1 and item_id is null and tag_no is null order by counted_at`, [no]),
  };
}

/** A phone tells what it still holds for an area. The server cannot know about lines in a hall without signal. */
export const reportPhone = (db: Db, user: User, no: string, p: PhoneReport) => db.tx(async t => {
  const area = areaOf(await lockRound(t, no, 'กำลังนับ', 'ตามของ'), p.location);
  need(isId(p.phoneId) && Number.isInteger(p.waiting) && p.waiting >= 0, 400, 'line_bad');
  if (area.counter.includes(user.userId)) await writePhone(t, user, no, p);      // a keeper who looks again holds up nobody
});
export const writePhone = (db: Db, user: User, no: string, p: PhoneReport) => db.q(
  `insert into ams_count_phone values ($1, $2, $3, $4, $5, $6, $7)
   on conflict (round_no, location, phone_id) do update
   set user_id = excluded.user_id, waiting = excluded.waiting, done = excluded.done, heard_at = excluded.heard_at`,
  [no, p.location, p.phoneId, user.userId, p.waiting, p.done === true, now().toISOString()]);

/** Phones that are still counting in an area or still hold lines of it. */
export const phonesAtWork = (db: Db, no: string, location: string) => db.q<PhoneAtWork>(
  `select u.name, p.waiting, p.heard_at as "heardAt" from ams_count_phone p join ams_user u using (user_id)
   where (p.round_no, p.location) = ($1, $2) and (p.waiting > 0 or not p.done) order by u.name`, [no, location]);
