// Takes the lines of the phones. A line may come twice, late
// and in any order. It is stored once and never changed.
import { isBuilding, judge } from '../shared/count.ts';
import {
  COUNT_FILE, type CountAnswer, type CountScan, type RoundStatus, type User,
} from '../shared/types.ts';
import { looksAfter } from './auth.ts';
import { now } from './clock.ts';
import { foundAgain, recordMissing, takeSignatureOff } from './count-effects.ts';
import type { Db } from './db.ts';
import { AppError, need } from './http.ts';

export type Row = Record<string, any>;
const NOT_NOW: Record<RoundStatus, string> = {
  'เตรียม': 'round_not_started', 'กำลังนับ': 'round_counting', 'ตามของ': 'round_following', 'ปิดแล้ว': 'round_closed',
};

/** The round with its areas, locked until the end of the
 *  transaction: a line and "area finished" never pass each other. */
export async function lockRound(db: Db, no: string, ...status: RoundStatus[]): Promise<Row> {
  const round = await db.one('select * from ams_count_round where round_no = $1 for update', [no]);
  if (!round) throw new AppError(404, 'round_unknown');
  need(status.includes(round.status), 409, NOT_NOW[round.status as RoundStatus]);
  return { ...round, areas: await db.q('select * from ams_count_area where round_no = $1 order by location', [no]) };
}

export function areaOf(round: Row, location: string): Row {
  const area = round.areas.find((a: Row) => a.location === location);
  if (!area) throw new AppError(404, 'area_unknown');
  return area;
}

/** Every line gets its own answer, so one bad line does not hold back the others of the phone. */
export const addLines = (
  db: Db, user: User, no: string, lines: CountScan[],
): Promise<CountAnswer[]> => db.tx(async t => {
  const round = await lockRound(t, no, 'กำลังนับ', 'ตามของ');
  const answers: CountAnswer[] = [];
  for (const line of lines)
    answers.push(await t.tx(part => addLine(part, user, round, line)).catch(e => refusal(line, e)));
  return answers;
});
/** Also an error nobody has thought of is an answer. Without
 *  one the phone would send the same lines again for ever. */
function refusal(line: CountScan, e: Error): CountAnswer {
  if (!(e instanceof AppError)) console.error(e);
  return { lineId: line?.lineId, refused: e instanceof AppError ? e.code : 'server' };
}

async function addLine(db: Db, user: User, round: Row, s: CountScan): Promise<CountAnswer> {
  checkShape(s, round.round_no);
  const item = await db.one(
    `select item_id, tag_no, plant, status from ams_item
     where item_id = $1 or ($1::text is null and tag_no = $2)`, [s.itemId, s.tagNo]);
  const hint = await hintFor(db, round, item, s.tagNo);
  const known = await db.one('select * from ams_count_line where line_id = $1', [s.lineId]);
  if (known) {                                        // sent twice: the phone did not get our first answer
    need(known.counted_by === user.userId && known.round_no === round.round_no, 409, 'line_bad');
    return { lineId: s.lineId, result: known.result, hint: known.result === 'นอกทะเบียน' ? hint : null };
  }

  need(!isBuilding(item?.tag_no ?? s.tagNo), 409, 'count_building');
  const want = await db.one('select * from ams_count_expected where (round_no, item_id) = ($1, $2)',
    [round.round_no, item?.item_id]);
  const area = areaOf(round, s.location ?? want?.location);
  need(mayAdd(user, round, area, s), 403, round.status === 'กำลังนับ' ? 'not_counter' : 'not_follower');
  await checkScan(db, round, s, item);

  const at = timeOf(s, round), earlier = await lineBefore(db, round, s, item);
  need(!s.recountOf || earlier, 409, 'line_bad');
  if (area.finished_at) await checkSomebodyElse(db, user, area, s, item, at);
  if (!s.location) await checkEvidence(db, user, s, earlier);

  // Does this line take the place of the earlier one? Yes when the user says so, and when the earlier
  // one was a find that had no item yet. And once the area is finished, a second look is always a
  // recount. Before that the two lines are just two looks at the same thing, and the newest one counts.
  const replaces = earlier && (s.recountOf || !earlier.item_id || (area.finished_at && at > area.finished_at));
  const result = judge(want && { location: want.location, room: want.room, roomMatters: want.room_matters }, s);
  await db.q(
    `insert into ams_count_line (line_id, round_no, item_id, tag_no, result, found_location, found_room,
                                 condition, confirm_method, note, counted_by, counted_at, received_at, recount_of)
     values ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14)`,
    [s.lineId, round.round_no, item?.item_id ?? null, s.tagNo, result, s.location, s.room,
      s.condition, s.method, s.note || null, user.userId, at, now().toISOString(), replaces ? earlier.line_id : null]);

  if (want) await foundAgain(db, item!, want.item_status, user);
  await takeSignatureOff(db, round, want?.location ?? s.location, user);
  // the earlier line was a mistake, it was not this item at all: then nobody has seen the item of that line
  const mistake = replaces && earlier.item_id && earlier.item_id !== item?.item_id;
  if (mistake && round.status === 'ตามของ') await recordMissing(db, round, user);
  return { lineId: s.lineId, result, hint: result === 'นอกทะเบียน' ? hint : null };
}

/** Numbers made by a phone: for a line, a photo, the phone itself. */
export const isId = (v: unknown): v is string =>
  typeof v === 'string' && /^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i.test(v);
const METHODS = ['สแกน', 'รูป', 'เอกสาร'];
const CONDITIONS = [null, 'ใช้งานอยู่', 'ไม่ได้ใช้', 'ชำรุด'];
const fits = (v: unknown, most: number) =>
  v == null || (typeof v === 'string' && v.length <= most && !v.includes('\0'));

/** A page can only send what fits. This stops everything else before it reaches the database. */
function checkShape(s: CountScan, no: string) {
  const complete = (ok: unknown) => need(ok, 400, 'line_bad');
  complete(s?.roundNo === no && isId(s.lineId) && (!s.recountOf || isId(s.recountOf)));
  complete(METHODS.includes(s.method!) && CONDITIONS.includes(s.condition));
  complete(fits(s.itemId, 12) && fits(s.tagNo, 25) && fits(s.location, 10) && fits(s.room, 8) && fits(s.note, 200));
  // a find without a label has a description
  complete(s.method === 'สแกน' ? s.tagNo : s.itemId || s.tagNo || s.note);
  complete(s.countedAt ? !isNaN(Date.parse(s.countedAt)) : s.method !== 'สแกน');
  // a scan has a place, a paper has none
  complete(s.location ? s.method !== 'เอกสาร' : s.itemId && s.method !== 'สแกน');
}
/** The label that was scanned is the label of the item, and the room is one of this area. */
async function checkScan(db: Db, round: Row, s: CountScan, item?: Row) {
  need(!item || s.method !== 'สแกน' || s.tagNo === item.tag_no, 409, 'line_bad');
  need(!s.room || await db.one('select 1 from ams_room where (plant, location, room) = ($1, $2, $3)',
    [round.plant, s.location, s.room]), 409, 'line_bad');
}

/** While the round is counting only the counters of the area. Afterwards every
 *  counter of the round may look again, and the keeper. A line without a place
 *  says that somebody checked a photo or a paper: that is always the keeper. */
function mayAdd(user: User, round: Row, area: Row, s: CountScan) {
  const keeper = looksAfter(user, { plant: round.plant, location: area.location });
  if (!s.location) return keeper;
  if (round.status === 'กำลังนับ') return area.counter.includes(user.userId);
  return keeper || round.areas.some((a: Row) => a.counter.includes(user.userId));
}

/** The time stands on the phone, and its clock can be wrong. Nothing was counted before the lock or after it
 *  got here: such a time says nothing, and the arrival is the last moment the thing can have been seen. The
 *  counting date in SAP comes from it. At a desk with a network the page sends no time. */
function timeOf(s: CountScan, round: Row) {
  const at = Date.parse(s.countedAt), arrived = now().getTime();
  return new Date(at >= Date.parse(round.locked_at) && at <= arrived ? at : arrived).toISOString();
}

/** What counted until now: the line the user points at, or the one about the same
 *  item or label. A line that another one has replaced already is history. */
const lineBefore = (db: Db, round: Row, s: CountScan, item?: Row) => db.one(
  `select * from ams_count_line l
   where round_no = $1 and (line_id = $2 or item_id = $3 or (item_id is null and tag_no = $4))
     and not exists (select 1 from ams_count_line again where again.recount_of = l.line_id)
   order by line_id = $2 desc, result = 'หาไม่เจอ', counted_at desc, received_at desc limit 1`,
  [round.round_no, s.recountOf ?? null, item?.item_id, s.tagNo]);

/** After the end of an area nobody checks his own count. หาไม่เจอ is no count: there he may go in and
 *  look for the first time. And a line that was still on his phone is no second look, but only as long
 *  as his phone may hold one: the time of a line alone proves nothing, it comes from the phone. */
async function checkSomebodyElse(
  db: Db, user: User, area: Row, s: CountScan, item: Row | undefined, at: string,
) {
  const own = await db.one(
    `select 1 from ams_count_line
     where round_no = $1 and counted_by = $2 and counted_at <= $3 and result <> 'หาไม่เจอ'
       and (item_id = $4 or (item_id is null and tag_no = $5) or line_id = $6) limit 1`,
    [area.round_no, user.userId, area.finished_at, item?.item_id, s.tagNo, s.recountOf]);
  if (!own) return;
  const phones = await db.one(
    `select bool_and(done and waiting = 0) as empty from ams_count_phone
     where (round_no, location, user_id) = ($1, $2, $3)`, [area.round_no, area.location, user.userId]);
  need(at <= area.finished_at && !phones!.empty, 409, 'same_counter');
}

/** "I have it at home" on the telephone is no evidence. A photo of the label from the holder is,
 *  or a paper such as a repair receipt. Whoever has sent the photo is not the one who checks it. */
async function checkEvidence(db: Db, user: User, s: CountScan, earlier?: Row) {
  if (s.method === 'เอกสาร') return need(s.note, 409, 'no_paper');
  const photos = await db.q('select added_by from ams_file where line_id = $1 and kind = $2',
    [earlier?.line_id, COUNT_FILE.holder]);
  need(photos.length, 409, 'no_photo');
  need(photos.some(p => p.added_by !== user.userId), 409, 'own_photo');
}

/** What the counter should know about something that is not on the list. */
async function hintFor(
  db: Db, round: Row, item: Row | undefined, tagNo: string | null,
): Promise<string | null> {
  if (item?.status === 'ตัดออกแล้ว') return 'count_retired';
  if (item) return item.plant === round.plant ? 'count_new_item' : 'count_other_plant';
  if (!tagNo) return null;
  const tag = await db.one('select closed_on from ams_tag where tag_no = $1', [tagNo]);
  return !tag ? 'tag_unknown' : tag.closed_on ? 'tag_closed' : 'tag_reserved';
}
