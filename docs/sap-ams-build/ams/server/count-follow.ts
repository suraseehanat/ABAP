// After the count: every line that is not ตรง has one person who follows it, a day, and in the end an answer.
import { COUNT_FILE, type CountFollow, type User } from '../shared/types.ts';
import { now, today } from './clock.ts';
import { isId, type Row } from './count-lines.ts';
import { keepersOf, mayFollow } from './count-people.ts';
import type { Db } from './db.ts';
import { addFile } from './files.ts';
import { AppError, need } from './http.ts';

const dayOf = (time: string) => `(${time}::timestamptz at time zone 'Asia/Bangkok')::date`;
// the sample company gives the keepers until the end of the month
const DAYS = 4;
const RETIRED = 'ตัดออกแล้ว';

/** The lines to follow, the open ones first: what is not ตรง, and what
 *  is in doubt. An answered line stays in the list with its answer. */
export async function followList(db: Db, round: Row): Promise<CountFollow[]> {
  const rows = await db.q(
    `select l.*, coalesce(i.tag_no, l.tag_no) as tag, i.name, i.serial_no, i.status, i.plant, i.location,
            e.item_id is not null as listed, e.location as want_location, e.room as want_room, w.*,
            q.request_no, q.status as request_status, q.approved_by, ${FILES} as files, ${NOTES} as notes
     from ams_count_last l
     left join ams_count_expected e using (round_no, item_id)
     left join ams_item i using (item_id)
     left join lateral ${REQUEST} q on true
     left join lateral ${DOUBT} w on true
     where l.round_no = $1 and (l.result <> 'ตรง' or w.written_off or w.two_places or w.no_photo)
     order by l.counted_at, l.item_id`, [round.round_no, round.locked_at]);
  const keepers = await keepersOf(db);
  const due = dueDay(round);
  const lines = rows.map(r => toFollow(r, round.plant, keepers, due));
  return [...lines.filter(l => !l.answer), ...lines.filter(l => l.answer)];
}
const FILES = `(
  select coalesce(json_agg(json_build_object('fileId', f.file_id, 'kind', f.kind, 'mime', f.mime,
                                              'by', f.added_by) order by f.file_id), '[]')
  from ams_file f join ams_count_line x using (line_id) where (x.round_no, x.thing) = (l.round_no, l.thing))`;
const NOTES = `(
  select coalesce(json_agg(json_build_object('note', n.note, 'by', u.name, 'at', n.noted_at) order by n.note_id desc), '[]')
  from ams_count_note n join ams_user u on u.user_id = n.noted_by where n.line_id = l.line_id)`;
/** The request that settles a line: a write-off for what is lost, a move for what stands somewhere
 *  else, or a write-off too, because then nobody can move it any more. A handover changes neither.
 *  What was finished before the lock has nothing to do with this round. A write-off has no hour,
 *  only a day. But whatever is on the locked list was not written off yet at that moment. */
const REQUEST = `(
  select r.request_no, r.status, r.approved_by from ams_request_item x join ams_request r using (request_no)
  where x.item_id = l.item_id and case l.result when 'หาไม่เจอ' then r.type = 'ตัดออก'
                                                when 'ผิดที่' then r.type in ('ย้ายที่', 'ตัดออก')
                                                else r.type <> 'ส่งมอบ' end
    and (r.status in ('รออนุมัติ', 'รอบัญชี')
      or r.status = 'เสร็จ' and coalesce(r.confirmed_at >= $2,
                                         e.item_id is not null or r.approved_on > ${dayOf('$2')}))
  order by r.approved_by is null, r.request_no desc limit 1)`;

/** Three reasons to look again at something that was seen. The item is written
 *  off as lost already. Or two people saw it in two places: it was moved during
 *  the count, or there are two labels, and a third person has to go there. Or the
 *  photo that takes the place of the scan is still on a phone, or was never sent. */
const DOUBT = `(
  select exists (select 1 from ams_request_item x join ams_request r using (request_no)
                 where x.item_id = l.item_id and x.found_again and r.status = 'รอบัญชี') as written_off,
         l.recount_of is null and count(distinct x.counted_by) = 2
           and count(distinct (x.found_location, case when e.room_matters then x.found_room end)) > 1 as two_places,
         l.item_id is not null and l.confirm_method = 'รูป' and not exists (
           select 1 from ams_file f join ams_count_line y using (line_id)
           where (y.round_no, y.thing) = (l.round_no, l.thing)) as no_photo
  from ams_count_line x
  where (x.round_no, x.item_id) = (l.round_no, l.item_id) and x.found_location is not null
    and not exists (select 1 from ams_count_line again where again.recount_of = x.line_id))`;
const WRITTEN_OFF = 'เห็นของแล้ว แต่อนุมัติตัดออกไปแล้ว ให้คนขอยกเลิกคำขอ', TWO_PLACES = 'สองคนเห็นคนละที่ ให้คนที่สามไปดู';
const NO_PHOTO = 'ยืนยันด้วยรูป แต่รูปยังไม่มาถึง ให้คนนับเปิดหน้าตรวจนับจนส่งครบ หรือให้คนอื่นไปนับซ้ำ';

function toFollow(r: Row, plant: string, keepers: Map<string, string>, due: string | null): CountFollow {
  const at = keeperOf(r, plant);
  const keeper = at && (keepers.get(`${at.plant} ${at.location}`) ?? `ผู้ดูแลพื้นที่ ${at.location} ยังไม่มี`);
  return {
    lineId: r.line_id, itemId: r.item_id, tagNo: r.tag, name: r.name ?? r.note ?? 'ของที่มีป้ายแต่ไม่อยู่ในระบบ',
    serialNo: r.serial_no, result: r.result,
    why: r.written_off ? WRITTEN_OFF : r.two_places ? TWO_PLACES : r.no_photo ? NO_PHOTO : null,
    want: r.listed ? wanted(r) : null, found: found(r),
    who: keeper ?? 'บัญชีสินทรัพย์', keeperOf: at, due, answer: answerOf(r, plant),
    request: r.request_no ? { requestNo: r.request_no, status: r.request_status, approved: !!r.approved_by } : null,
    notes: r.notes, files: r.files,
  };
}
const wanted = (r: Row) => ({ location: r.want_location, room: r.want_room });
const found = (r: Row) => ({ location: r.found_location, room: r.found_room });
/** One matter, one person: the keeper of the item, also when it has been written off meanwhile.
 *  Nobody looks after what was not in the books at the lock, so that goes to accounting. */
const keeperOf = (r: Row, plant: string): CountFollow['keeperOf'] =>
  r.listed ? { plant, location: r.want_location }
    : !r.item_id || r.status === RETIRED ? null : { plant: r.plant, location: r.location };
/** What settles a line, in words. A recount that found the item needs none: then the result is ตรง. */
function answerOf(r: Row, plant: string): string | null {
  if (r.written_off) return null;
  if (r.approved_by) return `${r.request_no} อนุมัติแล้ว`;
  if (r.files.some((f: Row) => f.kind === COUNT_FILE.returned)) return 'คืนเจ้าของแล้ว';
  if (r.item_id && !r.listed && r.plant === plant && r.status !== RETIRED) return 'เป็นของในทะเบียน AMS แล้ว';
  return null;
}
function dueDay(round: Row): string | null {
  if (!round.areas.every((a: Row) => a.finished_at)) return null;
  const last = Math.max(...round.areas.map((a: Row) => Date.parse(a.finished_at)));
  return today(new Date(last + DAYS * 24 * 3600_000));
}

// ---------- what people add to a line
async function lineOf(db: Db, lineId: string): Promise<Row> {
  const line = isId(lineId) && await db.one(
    `select l.*, i.plant, i.location, i.status, r.plant as round_plant, r.status as round_status,
            e.item_id is not null as listed, e.location as want_location, e.holder_no
     from ams_count_line l join ams_count_round r using (round_no)
     left join ams_count_expected e using (round_no, item_id) left join ams_item i using (item_id)
     where l.line_id = $1`, [lineId]);
  if (!line) throw new AppError(404, 'line_unknown');
  return line;
}
const mustBeOpen = (line: Row) => need(line.round_status !== 'ปิดแล้ว', 409, 'round_closed');
const follows = (u: User, r: Row) =>
  mayFollow(u, r.round_plant, { keeperOf: keeperOf(r, r.round_plant), found: found(r) });

/** Where somebody looked and whom he asked. */
export async function addNote(db: Db, user: User, lineId: string, note: string) {
  const line = await lineOf(db, lineId);
  mustBeOpen(line);
  const words = String(note ?? '').trim();
  need(follows(user, line), 403, 'not_follower');
  need(words && words.length <= 200, 422, 'note_missing');
  await db.q('insert into ams_count_note (line_id, note, noted_by, noted_at) values ($1, $2, $3, $4)',
    [lineId, words, user.userId, now().toISOString()]);
}

export interface LineFile { kind: string; key: string | null; mime: string; data: Buffer }
/** A photo or a paper for a line. key is made by the phone: the same photo sent twice is stored once. The
 *  photo of a counter is welcome after the end of the round too: the line it proves has counted already. */
export const addLineFile = (db: Db, user: User, lineId: string, f: LineFile): Promise<number> => db.tx(async t => {
  const line = await lineOf(t, lineId);
  if (f.kind !== COUNT_FILE.seen) mustBeOpen(line);
  need(mayAttach(user, line, f.kind), 403, 'not_follower');
  need(!f.key || isId(f.key), 400, 'line_bad');
  const known = f.key && await t.one('select file_id from ams_file where phone_key = $1', [f.key]);
  if (known) return known.file_id;
  const id = await addFile(t, { lineId, kind: f.kind }, f.mime, f.data, user.userId);
  await t.q('update ams_file set phone_key = $2 where file_id = $1', [id, f.key]);
  return id;
});
/** The proof that something went back to its owner settles a line, so it is not for everybody. */
function mayAttach(u: User, r: Row, kind: string): boolean {
  if (kind === COUNT_FILE.seen) return r.counted_by === u.userId;
  if (kind === COUNT_FILE.holder) return !!u.employeeNo && r.holder_no === u.employeeNo && r.result === 'หาไม่เจอ';
  if (kind === COUNT_FILE.returned) return follows(u, r) && r.result === 'นอกทะเบียน';
  return kind === COUNT_FILE.paper && follows(u, r);
}
