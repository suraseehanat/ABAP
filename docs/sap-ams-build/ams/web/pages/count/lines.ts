// Which items of a room are still missing, and how a scan becomes a line. No network is needed for either.
import { isBuilding, judge } from '../../../shared/count.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import type { CountListItem, User } from '../../../shared/types.ts';
import { ApiError } from '../../api.ts';
import { timeNow } from '../../offline/list.ts';
import type { KeptLine } from '../../offline/store.ts';
import type { Work } from './kept.ts';

export const OUTSIDE = '';                            // the "room" of things that stand in no room, for example the car
export const roomLabel = (room: string) => room || 'นอกห้อง';

export const itemsOf = (w: Work, room?: string) =>
  w.list.items.filter(i => i.location === w.area.location && (room === undefined || (i.room ?? OUTSIDE) === room));
/** The lines that say something: not those the server refused, nor those the counter has taken back with ไม่ใช่ชิ้นนี้. */
const valid = (w: Work) => {
  const lines = w.lines.filter(l => l.state !== 'refused');
  return lines.filter(l => !lines.some(x => x.recountOf === l.lineId && x.itemId !== l.itemId));
};
/** Not seen by this phone, nor by anybody else when the list was loaded. */
export const missing = (w: Work, room?: string) => {
  const lines = valid(w);
  return itemsOf(w, room).filter(i => !i.seen && !lines.some(l => l.itemId === i.itemId));
};

type Seen = Pick<KeptLine, 'method'> & Partial<Pick<KeptLine, 'tagNo' | 'note' | 'condition' | 'recountOf'>>;
/** A new line for something that stands in the room of the counter. item is empty for a thing that is not on the list. */
export function lineFor(user: User, w: Work, item: CountListItem | undefined, s: Seen): KeptLine {
  const at = { location: w.area.location, room: w.room || null };
  return {
    lineId: crypto.randomUUID(), roundNo: w.list.roundNo, countedAt: timeNow(w.list), state: 'waiting',
    userId: user.userId, userName: user.name,
    itemId: item?.itemId ?? null, tagNo: item?.tagNo ?? s.tagNo ?? null, name: item?.name ?? s.note ?? 'ของที่ไม่อยู่ในรายการ',
    ...at, condition: s.condition ?? 'ใช้งานอยู่', method: s.method, note: s.note, recountOf: s.recountOf ?? null,
    result: judge(item, at), hint: item || !s.tagNo ? null : 'count_unknown_yet',
  };
}

const ECHO = 60_000;
/** A label was read. again: this counter has just read it here, for example with the camera still on it. After a minute, or
 *  for somebody else, it is a new line: a colleague may have seen the thing somewhere else in between, and whoever counts
 *  again is not told the first result. */
export function readLabel(user: User, w: Work, text: string): { line: KeptLine; again: boolean } {
  const tagNo = tagFromScan(text);
  if (!tagNo) throw new ApiError('not_ours');
  if (isBuilding(tagNo)) throw new ApiError('count_building');
  const own = valid(w).findLast(l => l.tagNo === tagNo && l.userId === user.userId);
  const here = own?.location === w.area.location && own.room === (w.room || null);
  if (here && Date.parse(timeNow(w.list)) - Date.parse(own.countedAt) < ECHO) return { line: own, again: true };
  const item = w.list.items.find(i => i.tagNo === tagNo);
  const said = { condition: own?.condition, recountOf: own?.recountOf };           // what he has said about it stays true
  return { line: lineFor(user, w, item, { tagNo, method: 'สแกน', ...said }), again: false };
}
