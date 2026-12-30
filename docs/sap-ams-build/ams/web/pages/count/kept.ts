// What the counting pages read from the phone. They never wait for the server: it only refreshes what lies here.
import { useEffect, useState } from 'react';
import type { User } from '../../../shared/types.ts';
import { noAnswer } from '../../api.ts';
import { keptList, loadList } from '../../offline/list.ts';
import { problem, send } from '../../offline/send.ts';
import { areaKey, keepArea, newArea, onChange, phone, type KeptArea, type KeptLine, type KeptList } from '../../offline/store.ts';
import { go } from '../../router.ts';
import { useAction } from '../../ui.tsx';

/** Reads something from the phone, and again whenever a line, a photo or a list has changed. */
export function useKept<T>(read: () => Promise<T>, deps: unknown[] = []): T | undefined {
  const [value, set] = useState<T>();
  useEffect(() => {
    let here = true;
    const show = (v: T) => { if (here) set(v); };
    const look = () => { read().then(show, () => { }); };
    look();
    const off = onChange(look);
    return () => { here = false; off(); };
  }, deps);
  return value;
}
export function useOnline() {
  const [online, set] = useState(navigator.onLine);
  useEffect(() => {
    const look = () => set(navigator.onLine);
    const signals = ['online', 'offline'];
    signals.forEach(s => addEventListener(s, look));
    return () => signals.forEach(s => removeEventListener(s, look));
  }, []);
  return online;
}

export interface Refusal { id: string; name: string; why: string }
/** others: who used this phone before, one name for each line that waits until he logs in again. */
export interface Queue { waiting: number; photos: number; others: string[]; refused: Refusal[]; problem: string }
/** What still has to go to the server, and what the server did not take. */
export const useQueue = (user: User) => useKept<Queue>(async () => {
  const db = await phone();
  const lines = await db.getAll('lines');
  const photos = (await db.getAll('photos')).filter(p => p.userId === user.userId);
  const mine = lines.filter(l => l.userId === user.userId);
  return {
    waiting: mine.filter(l => l.state === 'waiting').length,
    others: lines.filter(l => l.state === 'waiting' && l.userId !== user.userId).map(l => l.userName),
    photos: photos.filter(p => !p.refused).length,
    refused: [
      ...mine.filter(l => l.refused).map(l => ({ id: l.lineId, name: `${l.name} ${l.location ?? ''}`, why: l.refused! })),
      ...photos.filter(p => p.refused).map(p => ({ id: p.photoId, name: p.kind, why: p.refused! })),
    ],
    problem,
  };
}, [user.userId]);

/** The list on this phone, null when there is none. It is read again whenever there is a network, and with it the clock is
 *  compared again. load is for the button and says when that fails. For refresh the list that is here will do as well. */
export function useList(user: User, no: string) {
  const list = useKept(async () => await keptList(user, no) ?? null, [user.userId, no]);
  const { busy, error, run } = useAction();
  const load = () => run(() => loadList(user, no));
  const refresh = () => run(() => loadList(user, no).catch(async e => {
    if (!noAnswer(e) || !await keptList(user, no)) throw e;
  }));
  useEffect(() => {
    refresh();
    addEventListener('online', refresh);
    return () => removeEventListener('online', refresh);
  }, [user.userId, no]);
  return { list, busy, error, load, refresh };
}

export type ListOnPhone = ReturnType<typeof useList>;

/** One area of a round with everything counted on this phone. room: where the counter stands, undefined = still at the door. */
export interface Work { list: KeptList; area: KeptArea; lines: KeptLine[]; room?: string }
export const useWork = (user: User, no: string, location: string) => useKept(async (): Promise<Work | null> => {
  const list = await keptList(user, no);
  if (!list) return null;
  const db = await phone();
  const lines = (await db.getAll('lines')).filter(l => l.roundNo === no).sort((a, b) => a.countedAt.localeCompare(b.countedAt));
  return { list, lines, area: await db.get('areas', areaKey(no, location, user.userId)) ?? newArea(no, location, user.userId) };
}, [user.userId, no, location]);

/** The room stands in the address: a reload comes back to it, and a second tab cannot move the counter to another one. */
export const openRoom = ({ list, area }: Work, room?: string) =>
  go(`/count/${list.roundNo}/${area.location}` + (room === undefined ? '' : `?room=${encodeURIComponent(room)}`));
/** Whoever works in an area again has not finished it. */
export async function atWork(user: User, area: KeptArea, walked = area.walked) {
  await keepArea({ ...area, walked, done: false });
  send(user).catch(() => { });
}
