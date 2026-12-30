// Takes the lines of the phones. A line may come twice, late and in any order. It is stored once and never changed.
import { isBuilding, judge } from '../shared/count.ts';
import type { CountAnswer, CountScan, RoundStatus, User } from '../shared/types.ts';
import { looksAfter } from './auth.ts';
import { now } from './clock.ts';
import { audit, type Db } from './db.ts';
import { AppError, need } from './http.ts';
import { changeItem } from './items.ts';

export type Row = Record<string, any>;
const NOT_NOW: Record<RoundStatus, string> = {
  'เตรียม': 'round_not_started', 'กำลังนับ': 'round_counting', 'ตามของ': 'round_following', 'ปิดแล้ว': 'round_closed',
};

/** The round with its areas, locked until the end of the transaction: a line and "area finished" never pass each other. */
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
export const addLines = (db: Db, user: User, no: string, lines: CountScan[]): Promise<CountAnswer[]> => db.tx(async t => {
  const round = await lockRound(t, no, 'กำลังนับ', 'ตามของ');
  const answers: CountAnswer[] = [];
  for (const line of lines) {
    answers.push(await addLine(t, user, round, line).catch(e => {
      if (e instanceof AppError) return { lineId: line.lineId, refused: e.code };
      throw e;
    }));
  }
  return answers;
});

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

  const at = timeOf(s, round);
  const old = await older(db, round, s, item);
  need(!s.recountOf || (old && (!old.item_id || old.item_id === item?.item_id)), 409, 'line_bad');
  const again = old && area.finished_at && at > area.finished_at;
  need(!again || old.counted_by !== user.userId, 409, 'same_counter');
  if (!s.location) await checkEvidence(db, s, old);

  const result = judge(want && { location: want.location, room: want.room, roomMatters: want.room_matters }, s);
  const recountOf = old && (again || s.recountOf || !old.item_id) ? old.line_id : null;
  await db.q(
    `insert into ams_count_line (line_id, round_no, item_id, tag_no, result, found_location, found_room,
                                 condition, confirm_method, note, counted_by, counted_at, received_at, recount_of)
     values ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14)`,
    [s.lineId, round.round_no, item?.item_id ?? null, s.tagNo, result, s.location, s.room,
      s.condition, s.method, s.note || null, user.userId, at, now().toISOString(), recountOf]);

  if (want && item!.status === 'หาไม่เจอ') await giveBack(db, item!.item_id, want.item_status, user);
  await takeSignatureOff(db, round, want?.location ?? s.location, user);
  return { lineId: s.lineId, result, hint: result === 'นอกทะเบียน' ? hint : null };
}

/** Numbers made by a phone: for a line, a photo, the phone itself. */
export const isId = (v: unknown): v is string => typeof v === 'string' && /^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i.test(v);
const METHODS = ['สแกน', 'รูป', 'เอกสาร'];
const CONDITIONS = [null, 'ใช้งานอยู่', 'ไม่ได้ใช้', 'ชำรุด'];
const fits = (v: unknown, most: number) => v == null || (typeof v === 'string' && v.length <= most);

/** A page can only send what fits. This stops everything else before it reaches the database. */
function checkShape(s: CountScan, no: string) {
  const complete = (ok: unknown) => need(ok, 400, 'line_bad');
  complete(s.roundNo === no && isId(s.lineId) && (!s.recountOf || isId(s.recountOf)));
  complete(METHODS.includes(s.method!) && CONDITIONS.includes(s.condition));
  complete(fits(s.itemId, 12) && fits(s.tagNo, 25) && fits(s.location, 10) && fits(s.room, 8) && fits(s.note, 200));
  complete(s.itemId || s.tagNo || s.note);            // a find without a label has at least a description
  complete(s.countedAt ? !isNaN(Date.parse(s.countedAt)) : !s.location);
  complete(s.location ? s.method !== 'เอกสาร' : s.itemId && s.method !== 'สแกน');      // a scan has a place, a paper has none
}

/** While the round is counting only the counters of the area. Afterwards every counter of the round may look again, and the
 *  keeper. A line without a place says that somebody checked a photo or a paper: that is always the keeper. */
function mayAdd(user: User, round: Row, area: Row, s: CountScan) {
  const keeper = looksAfter(user, { plant: round.plant, location: area.location });
  if (!s.location) return keeper;
  if (round.status === 'กำลังนับ') return area.counter.includes(user.userId);
  return keeper || round.areas.some((a: Row) => a.counter.includes(user.userId));
}

/** The time stands on the phone, and its clock can be wrong. But nothing was counted before the lock or after it got here.
 *  A photo or a paper is checked at a desk with a network, so there the server can look at its own clock. */
function timeOf(s: CountScan, round: Row) {
  if (!s.countedAt) return now().toISOString();
  const at = Math.min(Math.max(Date.parse(s.countedAt), Date.parse(round.locked_at)), now().getTime());
  return new Date(at).toISOString();
}

/** The earlier line of the same thing: the find the user pointed at, or the newest one that is not itself a recount. */
const older = (db: Db, round: Row, s: CountScan, item?: Row) => s.recountOf
  ? db.one('select * from ams_count_line where (round_no, line_id) = ($1, $2)', [round.round_no, s.recountOf])
  : db.one(
    `select * from ams_count_line
     where round_no = $1 and recount_of is null and (item_id = $2 or (item_id is null and tag_no = $3))
     order by result = 'หาไม่เจอ', counted_at desc, received_at desc limit 1`, [round.round_no, item?.item_id, s.tagNo]);

/** "I have it at home" on the telephone is no evidence. A photo of the label is, or a paper such as a repair receipt. */
async function checkEvidence(db: Db, s: CountScan, old?: Row) {
  if (s.method === 'เอกสาร') return need(s.note, 409, 'no_paper');
  need(old && await db.one('select 1 from ams_file where line_id = $1', [old.line_id]), 409, 'no_photo');
}

/** Found again: the item gets back the status it had at the lock, for example ให้ยืม. */
const giveBack = (db: Db, itemId: string, locked: string, user: User) =>
  changeItem(db, itemId, { status: locked === 'หาไม่เจอ' ? 'พร้อมใช้' : locked }, user.userId);

/** A signature stands for the result the head has seen. A new line takes it off, and the head signs once more. */
async function takeSignatureOff(db: Db, round: Row, location: string, user: User) {
  const area = round.areas.find((a: Row) => a.location === location);
  if (!area?.signed_by) return;
  await db.q('update ams_count_area set signed_by = null, signed_at = null where (round_no, location) = ($1, $2)',
    [round.round_no, location]);
  await audit(db, 'ams_count_area', `${round.round_no} ${location}`, 'signed_by', area.signed_by, null, user.userId, now());
  area.signed_by = null;
}

/** What the counter should know about something that is not on the list. */
async function hintFor(db: Db, round: Row, item: Row | undefined, tagNo: string | null): Promise<string | null> {
  if (item?.status === 'ตัดออกแล้ว') return 'count_retired';
  if (item) return item.plant === round.plant ? 'count_new_item' : 'count_other_plant';
  if (!tagNo) return null;
  const tag = await db.one('select closed_on from ams_tag where tag_no = $1', [tagNo]);
  return !tag ? 'tag_unknown' : tag.closed_on ? 'tag_closed' : 'tag_reserved';
}
