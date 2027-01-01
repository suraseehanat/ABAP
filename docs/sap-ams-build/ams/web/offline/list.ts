// The list of the round, taken along on the phone, and the clock the phone counts by.
import { CLOCK_LIMIT } from '../../shared/count.ts';
import type { CountList, MyCount, User } from '../../shared/types.ts';
import { api, noAnswer } from '../api.ts';
import { askToStay, keepApp } from './app.ts';
import { changed, phone, type KeptList } from './store.ts';

/** Loads the list and measures how far the clock of the phone is from the clock of the server. */
export async function loadList(user: User, no: string) {
  const asked = Date.now();
  const list = await api.get<CountList>(`/rounds/${no}/list`);
  const clockOff = (asked + Date.now()) / 2 - Date.parse(list.serverTime);
  const page = keepApp();
  await page.catch(() => { });                        // first the page: with the list alone nobody can count without a network
  await (await phone()).put('lists', { ...list, userId: user.userId, clockOff, stays: await askToStay() });
  changed();
  await page;                                         // if that failed, the counter has to know it before he goes
}
/** The list on the phone, or undefined when this user has never loaded it here. */
export async function keptList(user: User, no: string): Promise<KeptList | undefined> {
  const db = await phone();
  const list = await db.get('lists', no);
  if (list?.userId !== user.userId) return undefined;
  // long before the list itself? Then somebody has set the clock of the phone right, and it needs no help any more
  const early = Date.parse(list.serverTime) - Date.parse(timeNow(list));
  if (early > CLOCK_LIMIT) await db.put('lists', Object.assign(list, { clockOff: 0 }));
  return list;
}

/** The time of the server, also without a network. All phones of a round count by this one clock. */
export const timeNow = (list: KeptList) => new Date(Date.now() - list.clockOff).toISOString();
/** Minutes the phone is wrong, 0 when that does not matter. */
export const clockWrong = (list: KeptList) =>
  Math.abs(list.clockOff) > CLOCK_LIMIT ? Math.round(Math.abs(list.clockOff) / 60_000) : 0;

/** My rounds and areas. Without a network the last answer, marked as such. */
export async function myCount(user: User): Promise<MyCount & { fresh: boolean }> {
  const db = await phone();
  const key = `count ${user.userId}`;                 // a phone can go from hand to hand
  try {
    const answer = await api.get<MyCount>('/count');
    await db.put('own', answer, key);
    return { ...answer, fresh: true };
  } catch (e) {
    const last = await db.get('own', key);
    if (last && noAnswer(e)) return { ...last, fresh: false };
    throw e;
  }
}
/** Clears away rounds this user no longer works on, and lists of others. Lines that never reached the server stay, whatever
 *  happened to the round. */
export async function clearOld(user: User, mine: MyCount) {
  const db = await phone();
  const own = (of: { userId: string }) => of.userId === user.userId;
  const old = (of: { userId: string; roundNo: string }) => own(of) && !mine.rounds.some(r => r.roundNo === of.roundNo);
  for (const list of await db.getAll('lists')) if (!own(list) || old(list)) await db.delete('lists', list.roundNo);
  for (const area of await db.getAll('areas')) if (old(area)) await db.delete('areas', area.key);
  for (const line of await db.getAll('lines')) if (old(line) && line.state === 'sent') await db.delete('lines', line.lineId);
}
