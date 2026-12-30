// What the counting pages read from the phone. They never wait for the server: it only refreshes what lies here.
import { useEffect, useState } from 'react';
import type { User } from '../../../shared/types.ts';
import { messageOf } from '../../api.ts';
import { keptList, loadList } from '../../offline/list.ts';
import { problem, send } from '../../offline/send.ts';
import { areaKey, keepArea, newArea, onChange, phone, type KeptArea, type KeptLine, type KeptList } from '../../offline/store.ts';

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
/** others: lines of somebody who used this phone before and has to log in again. */
export interface Queue { waiting: number; photos: number; others: number; refused: Refusal[]; problem: string }
/** What still has to go to the server, and what the server did not take. */
export const useQueue = (user: User) => useKept<Queue>(async () => {
  const db = await phone();
  const lines = await db.getAll('lines');
  const photos = (await db.getAll('photos')).filter(p => p.userId === user.userId);
  const mine = lines.filter(l => l.userId === user.userId);
  return {
    waiting: mine.filter(l => l.state === 'waiting').length,
    others: lines.filter(l => l.state === 'waiting' && l.userId !== user.userId).length,
    photos: photos.filter(p => !p.refused).length,
    refused: [
      ...mine.filter(l => l.refused).map(l => ({ id: l.lineId, name: `${l.name} ${l.location ?? ''}`, why: l.refused! })),
      ...photos.filter(p => p.refused).map(p => ({ id: p.photoId, name: p.kind, why: p.refused! })),
    ],
    problem,
  };
}, [user.userId]);

export interface Work { list: KeptList; area: KeptArea; lines: KeptLine[] }
/** One area of a round with everything counted on this phone. The list is read again from the server when there is one. */
export function useWork(user: User, no: string, location: string) {
  const [error, setError] = useState('');
  const work = useKept(async (): Promise<Work | null> => {
    const list = await keptList(no);
    if (!list) return null;
    const db = await phone();
    const lines = (await db.getAll('lines')).filter(l => l.roundNo === no).sort((a, b) => a.countedAt.localeCompare(b.countedAt));
    return { list, lines, area: await db.get('areas', areaKey(no, location)) ?? newArea(no, location, user.userId) };
  }, [no, location]);
  const refresh = () => loadList(no).then(() => setError(''), e => setError(messageOf(e)));
  useEffect(() => { refresh(); }, [no]);
  return { work, error, refresh };
}
/** Changes where the counter stands. Whoever works in an area again has not finished it. */
export async function moveTo(user: User, area: KeptArea, to: Partial<KeptArea>) {
  await keepArea({ ...area, userId: user.userId, done: false, ...to });
  send(user).catch(() => { });
}
