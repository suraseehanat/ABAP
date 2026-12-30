// The list of the round, taken along on the phone, and the clock the phone counts by.
import { CLOCK_LIMIT } from '../../shared/count.ts';
import type { CountList, MyCount } from '../../shared/types.ts';
import { api, ApiError } from '../api.ts';
import { keepApp } from './app.ts';
import { changed, phone, type KeptList } from './store.ts';

/** Loads the list and measures how far the clock of the phone is from the clock of the server. */
export async function loadList(no: string): Promise<KeptList> {
  const asked = Date.now();
  const list = await api.get<CountList>(`/rounds/${no}/list`);
  const got = Date.now();
  const kept = { ...list, clockOff: (asked + got) / 2 - Date.parse(list.serverTime) };
  const page = keepApp();
  await page.catch(() => { });                        // first the page: with the list alone nobody can count without a network
  await (await phone()).put('lists', kept);
  changed();
  await page;                                         // if that failed, the counter has to know it before he goes
  return kept;
}
/** The list on the phone, or undefined when this phone has never loaded it. */
export const keptList = async (no: string) => (await phone()).get('lists', no);

/** The time of the server, also without a network. All phones of a round count by this one clock. */
export const timeNow = (list: KeptList) => new Date(Date.now() - list.clockOff).toISOString();
/** Minutes the phone is wrong, 0 when that does not matter. */
export const clockWrong = (list: KeptList) =>
  Math.abs(list.clockOff) > CLOCK_LIMIT ? Math.round(Math.abs(list.clockOff) / 60_000) : 0;

/** My rounds and areas. Without a network the last answer, marked as such. */
export async function myCount(userId: string): Promise<MyCount & { fresh: boolean }> {
  const db = await phone();
  const key = `count ${userId}`;                      // a phone can go from hand to hand
  try {
    const answer = await api.get<MyCount>('/count');
    await db.put('own', answer, key);
    return { ...answer, fresh: true };
  } catch (e) {
    const last = await db.get('own', key);
    if (last && e instanceof ApiError && e.code === 'offline') return { ...last, fresh: false };
    throw e;
  }
}
/** Clears away rounds this user no longer works on. Lines that never reached the server stay, whatever happened to the round. */
export async function clearOld(mine: MyCount) {
  const db = await phone();
  const alive = mine.rounds.map(r => r.roundNo);
  for (const list of await db.getAll('lists')) if (!alive.includes(list.roundNo)) await db.delete('lists', list.roundNo);
  for (const area of await db.getAll('areas')) if (!alive.includes(area.roundNo)) await db.delete('areas', area.key);
  for (const line of await db.getAll('lines'))
    if (!alive.includes(line.roundNo) && line.state === 'sent') await db.delete('lines', line.lineId);
}
