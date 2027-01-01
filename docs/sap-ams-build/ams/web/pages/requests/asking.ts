// What a user may ask for, and the item that goes into a request. The server checks all of it again.
import type { AskItem, Asking, User } from '../../../shared/types.ts';
import { api } from '../../api.ts';

export function mayAskFor(user: User): Asking[] {
  if (user.roles.some(r => r.role === 'ผู้ดูแลพื้นที่')) return ['ย้ายที่', 'ส่งมอบ', 'ตัดออก'];
  return user.employeeNo ? ['ส่งมอบ'] : [];
}
/** One item of the request with the parts that are fixed to it. */
export interface Chosen { main: AskItem; parts: AskItem[] }
/** A careful keeper scans the machine and then its arm as well: each thing still stands in the request once. */
export function addTo(all: Chosen[], c: Chosen): Chosen[] {
  const id = (i: AskItem) => i.item.itemId, now = [c.main, ...c.parts].map(id);
  if (all.some(x => x.parts.some(p => id(p) === id(c.main)))) return all;
  return [...all.filter(x => !now.includes(id(x.main))), c];
}

/** A tag or an item number gives exactly that item. Everything else is a search and gives suggestions. */
export async function lookUp(q: string): Promise<{ chosen?: Chosen; suggestions: AskItem[] }> {
  const found = await api.get<AskItem[]>('/request-items?' + new URLSearchParams({ q }));
  const main = found.find(f => f.item.itemId === q || f.item.tagNo === q);
  return main ? { chosen: { main, parts: found.filter(f => f !== main) }, suggestions: [] } : { suggestions: found };
}
