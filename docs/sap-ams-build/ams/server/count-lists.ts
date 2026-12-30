// The two long lists of a round: everything item by item, and what SAP hears about each number.
import type { CountDate, CountLine, CountThing } from '../shared/types.ts';
import { today } from './clock.ts';
import type { Row } from './count-lines.ts';
import type { Db } from './db.ts';

/** One entry per item of the list, seen or not, then the finds. Behind the line that counts
 *  stand the older ones of the same thing, as long as one of them counts at all. */
export async function countedThings(db: Db, no: string): Promise<CountThing[]> {
  const items = await db.q(
    `select e.*, i.tag_no, i.name from ams_count_expected e join ams_item i using (item_id)
     where round_no = $1 order by e.location, e.room, e.item_id`, [no]);
  const lines = await db.q(
    `select l.*, u.name as by_name, i.name, coalesce(i.tag_no, l.tag_no) as tag, t.line_id is not null as last,
            (select count(*) from ams_file f join ams_count_line x using (line_id)
             where (x.round_no, x.thing) = (l.round_no, l.thing)) as photos
     from ams_count_line l join ams_user u on u.user_id = l.counted_by
     left join ams_item i using (item_id) left join ams_count_last t using (line_id)
     where l.round_no = $1 order by last desc, l.counted_at desc, l.received_at desc`, [no]);

  const listed = new Set(items.map(i => i.item_id));
  const finds = lines.filter(l => l.last && !listed.has(l.item_id));
  return [...items.map(i => toItem(i, linesOf(i, lines))), ...finds.map(f => toFind(f, lines))];
}
/** Without a line that counts there is nothing to show: what was seen was another thing after all. */
function linesOf(i: Row, all: Row[]): Row[] {
  const own = all.filter(l => l.item_id === i.item_id);
  return own.some(l => l.last) ? own : [];
}
const toItem = (i: Row, lines: Row[]): CountThing => ({
  itemId: i.item_id, tagNo: i.tag_no, name: i.name, want: { location: i.location, room: i.room }, itemStatus: i.item_status,
  lines: lines.map(toLine), photos: lines[0]?.photos ?? 0,
});
const toFind = (f: Row, all: Row[]): CountThing => ({
  itemId: f.item_id, tagNo: f.tag, name: f.name ?? f.note ?? 'ของที่มีป้ายแต่ไม่อยู่ในระบบ', want: null, itemStatus: null,
  lines: chain(f, all).map(toLine), photos: f.photos,
});
/** The line, the one it counts again, and so on: the grinder
 *  with its new label, then the grinder without one. */
function chain(line: Row, all: Row[]): Row[] {
  const before = all.find(l => l.line_id === line.recount_of);
  return before ? [line, ...chain(before, all)] : [line];
}
const toLine = (l: Row): CountLine => ({
  lineId: l.line_id, roundNo: l.round_no, itemId: l.item_id, tagNo: l.tag, name: l.name, result: l.result,
  location: l.found_location, room: l.found_room, condition: l.condition, method: l.confirm_method, note: l.note ?? undefined,
  countedBy: l.by_name, countedAt: l.counted_at, receivedAt: l.received_at, recountOf: l.recount_of,
});

type SeenDate = Omit<CountDate, 'status' | 'messageId' | 'sapMsg' | 'lastError'>;
/** One date for each SAP number: the last day somebody really saw an item of it. A paper is no look
 *  at the item, so a number that was only confirmed by paper keeps the date of the last count. */
export async function seenDates(db: Db, no: string): Promise<SeenDate[]> {
  const rows = await db.q(
    `select k.company_code, k.asset_no, k.sub_no,
            min(i.item_id) as item_id, min(i.name) as name, count(distinct i.item_id) as items,
            max(l.counted_at) filter (where l.result in ('ตรง', 'ผิดที่') and l.confirm_method in ('สแกน', 'รูป')) as seen_at
     from ams_count_expected e join ams_item i using (item_id)
     join ams_sap_link k on k.item_id = e.item_id and k.valid_to is null
     left join ams_count_line l on (l.round_no, l.item_id) = (e.round_no, e.item_id)
          and not exists (select 1 from ams_count_line x          -- a mistake: a later line says it was another thing
                          where x.recount_of = l.line_id and x.item_id is distinct from l.item_id)
     where e.round_no = $1 group by 1, 2, 3 order by 1, 2, 3`, [no]);
  return rows.map(r => ({
    companyCode: r.company_code, assetNo: r.asset_no, subNo: r.sub_no,
    itemId: r.item_id, name: r.name, items: r.items,
    day: r.seen_at ? today(new Date(r.seen_at)) : null,
  }));
}
/** The same dates with what has become of their messages.
 *  Those of a closed round are the ones that were sent then. */
export async function countDates(db: Db, no: string): Promise<CountDate[]> {
  const round = await db.one('select closed_dates from ams_count_round where round_no = $1', [no]);
  const dates: SeenDate[] = round?.closed_dates ?? await seenDates(db, no);
  const sent = await db.q(
    `select * from ams_outbox where kind = 'ผลตรวจนับ' and payload->>'count_note' = $1 order by message_id`, [no]);
  return dates.map(d => {
    const m = sent.findLast(s =>
      s.company_code === d.companyCode && s.asset_no === d.assetNo && s.sub_no === d.subNo);
    return {
      ...d, status: m?.status ?? null, messageId: m?.message_id ?? null,
      sapMsg: m?.sap_msg_id ? `${m.sap_msg_id} ${m.sap_msg_no}` : null, lastError: m?.last_error ?? null,
    };
  });
}
