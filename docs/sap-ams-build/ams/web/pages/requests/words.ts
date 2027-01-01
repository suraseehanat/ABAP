// Short words for a request: its state, what it is about, from where to where. All pages use the same ones.
import type { RequestView } from '../../../shared/types.ts';
import { place, tone } from '../../ui.tsx';

/** An approved move keeps the status รออนุมัติ until it has arrived. To a reader that is wrong, so the screen says รอรับของ. */
export const statusOf = (r: RequestView) => r.status === 'รออนุมัติ' && r.approvedBy ? 'รอรับของ' : r.status;
export const toneOf = (r: RequestView) => r.waitingFor ? 'Critical' : tone(r.status);

export const what = (r: RequestView) =>
  r.items[0].name + (r.items.length > 1 ? ` และอีก ${r.items.length - 1} ชิ้น` : '');

export function whereFrom(r: RequestView) {
  const places = new Set(r.items.map(i => place(i.from)));
  return places.size === 1 ? [...places][0] : `${places.size} ที่`;
}
/** From and to, as lines of a card. A handover is about people first, and the item may stay where it stands. */
export function fromTo(r: RequestView): [string, string][] {
  const giver = r.items[0].from.holderName;
  if (r.type === 'ตัดออก') return [['ที่ตั้ง', whereFrom(r)]];
  if (r.type !== 'ส่งมอบ') return [['จาก', whereFrom(r)], ['ไป', place(r.to)]];
  return [['จาก', giver ?? whereFrom(r)], ['ถึง', r.toHolderName ?? 'ผู้ดูแลพื้นที่'],
    ['ที่ตั้ง', r.to.location ? place(r.to) : `${whereFrom(r)} ที่เดิม`]];
}
export function way(r: RequestView) {
  const [from, to] = fromTo(r);
  return to ? `${from[1]} → ${to[1]}` : `ตัดออกเพราะ${r.reason.replace(' ให้', 'ให้')}`;
}
