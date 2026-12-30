// Tag numbers and labels. A number is handed out once, for one
// thing, for ever. A label is a copy of it and may be printed again.
import QRCode from 'qrcode';
import { LABEL_PHOTO, TAG_GROUPS, type PrintReason, type TagRow, type User } from '../shared/types.ts';
import { has, looksAfter } from './auth.ts';
import { now, today } from './clock.ts';
import { audit, type Db } from './db.ts';
import { AppError, need } from './http.ts';
import { itemByTag } from './items.ts';

const REASONS: PrintReason[] = ['ใบแรก', 'ไหม้', 'หลุด'];
// numbers of one group that are reserved but not printed yet
const MOST_FREE = 500;
type Row = Record<string, any>;
interface Wish { group: string; count: number; reservedFor: string }
interface Proof { reason: PrintReason; serialNo?: string; witness?: string }

/** Takes the next numbers of a group. The user chooses the
 *  group and says what they are for, never the number. */
export async function reserveTags(db: Db, user: User, want: Wish): Promise<string[]> {
  const group = String(want.group), { count } = want, reservedFor = String(want.reservedFor ?? '').trim();
  need(Object.hasOwn(TAG_GROUPS, group), 400, 'label_group');
  need(Number.isInteger(count) && count >= 1 && count <= 200, 400, 'label_count');
  need(reservedFor && reservedFor.length <= 60, 400, 'label_purpose');
  return db.tx(async t => {
    // a group has 9999 numbers for ever, and nobody can give one back
    const free = await t.one(
      `select count(*) as n from ams_tag t where tag_no like $1 and closed_on is null
          and not exists (select 1 from ams_tag_print p where p.tag_no = t.tag_no)`, [`TC-${group}-%`]);
    need(free!.n + count <= MOST_FREE, 409, 'label_too_many');
    const tags: string[] = [];
    while (tags.length < count) {
      const row = await t.one<{ tag_no: string }>(
        `insert into ams_tag (tag_no, reserved_for, reserved_by, reserved_at)
         select 'TC-${group}-' || lpad(nextval('ams_tag_${group.toLowerCase()}')::text, 4, '0'), $1, $2, $3
         on conflict do nothing returning tag_no`, [reservedFor, user.userId, now().toISOString()]);
      // no row: an old list brought this number along, take the next one
      if (row) tags.push(row.tag_no);
    }
    return tags;
  // the sequence is at 9999
  }).catch(e => { throw e.code === '2200H' ? new AppError(409, 'label_group_full') : e; });
}

/** Writes down one more copy of each label. All of them or
 *  none, so the sheet in the printer matches the list. */
export async function printTags(
  db: Db, user: User, tags: string[], reason: PrintReason, proof: string | null = null,
) {
  // everybody in the same order, so two people never wait for each other
  const each = [...new Set(tags)].sort();
  need(each.length, 400, 'label_none');
  need(REASONS.includes(reason), 400, 'label_reason');
  return db.tx(async t => {
    const copies: { tagNo: string; copyNo: number }[] = [];
    for (const tagNo of each) copies.push({ tagNo, copyNo: await newCopy(t, user, tagNo, reason, proof) });
    return copies;
  });
}
async function newCopy(
  t: Db, user: User, tag: string, reason: PrintReason, proof: string | null,
): Promise<number> {
  // a second person waits here
  const row = await t.one('select closed_on from ams_tag where tag_no = $1 for update', [tag]);
  need(row, 404, 'tag_unknown', { tag });
  need(!row!.closed_on, 409, 'label_closed', { tag });
  need(mayPrint(user, await itemByTag(t, tag)), 403, 'no_right', { tag });

  const last = await t.one('select * from ams_tag_print where tag_no = $1 order by copy_no desc limit 1', [tag]);
  if (last?.reason === reason && printedToday(last, user)) return last!.copy_no;
  need(!last || reason !== 'ใบแรก', 409, 'label_printed', { tag });
  need(last || reason === 'ใบแรก', 409, 'label_not_printed', { tag });
  const copyNo = (last?.copy_no ?? 0) + 1;
  await t.q(
    `insert into ams_tag_print (tag_no, copy_no, reason, printed_by, printed_at, proof)
     values ($1, $2, $3, $4, $5, $6)`,
    [tag, copyNo, reason, user.userId, now().toISOString(), proof]);
  return copyNo;
}
/** Asked twice on one day by the same person: the answer was
 *  lost or the paper jammed. It is still the same copy. */
const printedToday = (copy: Row, by: User) =>
  copy.printed_by === by.userId && today(new Date(copy.printed_at)) === today();
/** Labels belong to the keeper of the area. As long as the
 *  thing has not arrived, every keeper may print its number. */
const mayPrint = (user: User, item?: Row) => has(user, 'ผู้ดูแลพื้นที่') && (!item || looksAfter(user, item as any));

/** A copy for a burnt or lost label. Whoever stands at the machine proves first that it is this machine. */
export async function reprintTag(db: Db, user: User, tag: string, want: Proof) {
  const item = await itemByTag(db, tag);
  need(item, 409, 'label_not_printed');
  // before the serial number, or anybody could guess it here
  need(mayPrint(user, item), 403, 'no_right');
  const plain = (v?: string) => String(v ?? '').replace(/\s/g, '').toUpperCase();
  const witness = String(want.witness ?? '').trim();
  if (item!.serial_no) need(plain(want.serialNo) === plain(item!.serial_no), 409, 'label_serial');
  // a chair: a second pair of eyes compares the photo
  else need(witness && witness.length <= 40, 400, 'label_witness');
  return printTags(db, user, [tag], want.reason, item!.serial_no ? 'serial number ตรง' : `เทียบรูปกับ ${witness}`);
}

/** Closes a number for good: the order was cancelled, or the thing was sold. The row stays and says why. */
export async function closeTag(db: Db, user: User, tag: string, reason: string) {
  const why = String(reason ?? '').trim();
  need(why && why.length <= 60, 400, 'label_close_reason');
  await db.tx(async t => {
    const row = await t.one('select reserved_by, closed_on from ams_tag where tag_no = $1 for update', [tag]);
    need(row, 404, 'tag_unknown');
    need(!row!.closed_on, 409, 'label_closed');
    const item = await itemByTag(t, tag);
    need(mayClose(user, row!, item), 403, 'label_not_yours');
    need(!item || item.status === 'ตัดออกแล้ว', 409, 'label_in_use');
    await t.q('update ams_tag set closed_on = $2, closed_reason = $3 where tag_no = $1', [tag, today(), why]);
    await audit(t, 'ams_tag', tag, 'closed_reason', null, why, user.userId, now());
  });
}

const mayClose = (user: User, tag: Row, item?: Row) => has(user, 'บัญชีสินทรัพย์')
  || (item ? looksAfter(user, item as any) : tag.reserved_by === user.userId);

const PAGE = 200;

/** The numbers this user has to do with. state: free (never printed),
 *  printed or all. q looks into number, name and serial. */
export async function findLabels(
  db: Db, user: User, state = 'all', q = '',
): Promise<{ labels: TagRow[]; total: number }> {
  const rows = await db.q(
    `select t.*, i.item_id, i.name, i.plant, i.location, i.room, i.serial_no,
            p.copy_no, p.reason, p.printed_by, p.printed_at,
            (select max(f.taken_on) from ams_file f
             where f.item_id = i.item_id and f.kind = $2 and f.added_at >= p.printed_at) as photo_on
     from ams_tag t left join ams_item i using (tag_no)
     left join lateral (select * from ams_tag_print where tag_no = t.tag_no order by copy_no desc limit 1) p on true
     where ($3 = 'all' or (t.closed_on is null and (p.copy_no is null) = ($3 = 'free')))
       and strpos(lower(concat_ws(' ', t.tag_no, i.name, i.serial_no)), lower($1)) > 0
     order by t.tag_no`, [q.trim(), LABEL_PHOTO.stuck, state]);
  const mine = rows.filter(r => !r.item_id || has(user, 'บัญชีสินทรัพย์') || looksAfter(user, r as any));
  return { labels: mine.slice(0, PAGE).map(r => toLabel(r, user)), total: mine.length };
}
function toLabel(r: Row, user: User): TagRow {
  const own = !r.closed_on && mayPrint(user, r.item_id ? r : undefined);
  return {
    tagNo: r.tag_no, reservedFor: r.reserved_for, closedOn: r.closed_on, closedReason: r.closed_reason,
    itemId: r.item_id, name: r.name, location: r.location, room: r.room, hasSerial: !!r.serial_no,
    copyNo: r.copy_no ?? 0, reason: r.reason, printedAt: r.printed_at, photoOn: r.photo_on,
    print: !own ? null : !r.copy_no ? 'first' : printedToday(r, user) ? 'again' : null,
    close: !r.closed_on && !r.item_id && mayClose(user, r),
  };
}

// with one slash at the end, or a folder in the address would be lost: https://ams.example.com/tag
const tagUrl = () => (process.env.AMS_TAG_URL ?? 'https://tag.example.com').replace(/\/*$/, '/');
/** The QR of a label holds a link, so the camera of any phone opens the right
 *  page. The address is only for labels: when AMS moves to another server,
 *  this name is pointed there and no label has to be printed again. */
export const linkOf = (tag: string) => new URL(tag, tagUrl()).href;
/** Level H repairs up to 30 % of the code, burnt or dirty. margin
 *  4 is the white edge without which a camera finds no QR. */
export const qrOf = (tag: string) =>
  QRCode.toString(linkOf(tag), { type: 'svg', errorCorrectionLevel: 'H', margin: 4 });
