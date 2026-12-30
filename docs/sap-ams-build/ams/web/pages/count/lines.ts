// Which items of a room are still missing, and how a scan becomes a line. No network is needed for either.
import { isBuilding, judge } from '../../../shared/count.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import type { CountListItem, User } from '../../../shared/types.ts';
import { ApiError } from '../../api.ts';
import { timeNow } from '../../offline/list.ts';
import type { KeptLine } from '../../offline/store.ts';
import type { Work } from './kept.ts';

export const OUTSIDE = '';                            // the "room" of things that stand in no room, for example the car
export const roomName = (room: string) => room || 'นอกห้อง';

export const itemsOf = (w: Work, room?: string) =>
  w.list.items.filter(i => i.location === w.area.location && (room === undefined || (i.room ?? OUTSIDE) === room));
/** Not seen by this phone, nor by anybody else when the list was loaded. */
export const missing = (w: Work, room?: string) =>
  itemsOf(w, room).filter(i => !i.seen && !w.lines.some(l => l.itemId === i.itemId && l.state !== 'refused'));

type Seen = Pick<KeptLine, 'method'> & Partial<Pick<KeptLine, 'tagNo' | 'note' | 'condition' | 'recountOf'>>;
/** A new line for something that stands in the room of the counter. item is empty for a thing that is not on the list. */
export function lineFor(user: User, w: Work, item: CountListItem | undefined, s: Seen): KeptLine {
  const at = { location: w.area.location, room: w.area.room || null };
  return {
    lineId: crypto.randomUUID(), roundNo: w.list.roundNo, countedAt: timeNow(w.list), userId: user.userId, state: 'waiting',
    itemId: item?.itemId ?? null, tagNo: item?.tagNo ?? s.tagNo ?? null, name: item?.name ?? s.note ?? 'ของที่ไม่อยู่ในรายการ',
    ...at, condition: s.condition ?? 'ใช้งานอยู่', method: s.method, note: s.note, recountOf: s.recountOf ?? null,
    result: judge(item, at), hint: item || !s.tagNo ? null : 'count_unknown_yet',
  };
}

/** A label was read. again: it was read in this room before, and that line is still the newest one. */
export function readLabel(user: User, w: Work, text: string): { line: KeptLine; again: boolean } {
  const tagNo = tagFromScan(text);
  if (!tagNo) throw new ApiError('not_ours');
  if (isBuilding(tagNo)) throw new ApiError('count_building');
  const last = w.lines.findLast(l => l.tagNo === tagNo && l.state !== 'refused');
  if (last?.location === w.area.location && last.room === (w.area.room || null)) return { line: last, again: true };
  const item = w.list.items.find(i => i.tagNo === tagNo);
  return { line: lineFor(user, w, item, { tagNo, method: 'สแกน' }), again: false };
}
