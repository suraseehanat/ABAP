// Brings the lines from the phone to the server in the order they were counted, and the photos when no line is waiting.
// The browser cannot be trusted to do this while the page is closed (an iPhone never does), so the open page does it.
import type { CountAnswer, CountScan, FinishAnswer, User } from '../../shared/types.ts';
import { api, ApiError } from '../api.ts';
import { sendPhoto } from '../photo.ts';
import { areaKey, changed, phone, phoneId, type KeptLine, type KeptPhoto } from './store.ts';

const MANY = 50, EVERY = 30_000, PHOTO_TIME = 60_000;
let running: Promise<void> | undefined;
/** Why the last attempt stopped, as a message code. Empty when everything went well. */
export let problem = '';

/** One attempt at a time. Whoever asks while one is running waits for the same one. */
export const send = (user: User): Promise<void> => running ??= attempt(user).finally(() => { running = undefined; changed(); });

async function attempt(user: User) {
  try {
    await tell(user);
    while (await sendLines(user) || await sendOnePhoto(user));           // a new line goes before the next photo
    await tell(user);
    problem = '';
  } catch (e) {
    problem = e instanceof ApiError ? e.code : 'server';
    throw e;
  }
}

/** Lines of somebody else stay where they are: sent now they would carry the wrong name. */
export async function waitingLines(userId: string): Promise<KeptLine[]> {
  const lines = await (await phone()).getAll('lines');
  return lines.filter(l => l.state === 'waiting' && l.userId === userId).sort((a, b) => a.countedAt.localeCompare(b.countedAt));
}

/** Sends some lines and stores the answers. Returns false when no line is waiting. */
async function sendLines(user: User): Promise<boolean> {
  const all = await waitingLines(user.userId);
  if (!all.length) return false;
  const lines = all.filter(l => l.roundNo === all[0].roundNo).slice(0, MANY);
  const answers = await ask(lines);
  const tx = (await phone()).transaction('lines', 'readwrite');
  for (const line of lines) tx.store.put(withAnswer(line, answers.find(a => a.lineId === line.lineId)));
  await tx.done;
  changed();
  return true;
}
async function ask(lines: KeptLine[]): Promise<CountAnswer[]> {
  try {
    return await api.post(`/rounds/${lines[0].roundNo}/lines`, { lines: lines.map(toScan) });
  } catch (e) {
    if (!isFinal(e)) throw e;                         // no network, no login, a server in trouble: the lines wait
    return lines.map(l => ({ lineId: l.lineId, refused: e.code }));
  }
}
/** Refused for good: trying again would get the same answer. */
const isFinal = (e: unknown): e is ApiError =>
  e instanceof ApiError && e.status >= 400 && e.status < 500 && e.status !== 401;
const toScan = ({ userId, name, state, result, hint, refused, ...scan }: KeptLine): CountScan => scan;
const withAnswer = (line: KeptLine, a?: CountAnswer): KeptLine => a?.result
  ? { ...line, state: 'sent', result: a.result, hint: a.hint ?? null }
  : { ...line, state: 'refused', refused: a?.refused ?? 'line_bad' };

/** Sends the next photo whose line the server knows. A holder's photo belongs to a line that was never on this phone. */
async function sendOnePhoto(user: User): Promise<boolean> {
  const db = await phone();
  const early = (await db.getAll('lines')).filter(l => l.state !== 'sent').map(l => l.lineId);
  const ready = (p: KeptPhoto) => p.userId === user.userId && !p.refused && !early.includes(p.lineId);
  const p = (await db.getAll('photos')).find(ready);
  if (!p) return false;
  const path = `/lines/${p.lineId}/files?kind=${encodeURIComponent(p.kind)}&key=${p.photoId}`;
  try {
    await Promise.race([sendPhoto(path, p.photo), late()]);              // the key says that it is the same photo again
    await db.delete('photos', p.photoId);
  } catch (e) {
    if (!isFinal(e)) throw e;
    await db.put('photos', { ...p, refused: e.code });
  }
  changed();
  return true;
}
const late = () => new Promise<never>((_, no) => setTimeout(() => no(new ApiError('offline')), PHOTO_TIME));

/** Tells the server which areas this phone works in and how many lines it holds, but only when that has changed. */
async function tell(user: User) {
  const db = await phone();
  const lines = await waitingLines(user.userId);
  for (const area of (await db.getAll('areas')).filter(a => a.userId === user.userId)) {
    const { roundNo, location, done } = area;
    const waiting = lines.filter(l => l.roundNo === roundNo && l.location === location).length;
    const told = `${waiting} ${done}`;
    if (told === area.told) continue;
    await api.post(`/rounds/${roundNo}/phone`, { phoneId: await phoneId(), location, waiting, done }).catch(e => {
      if (!isFinal(e)) throw e;                       // a round that is closed no longer wants to know
    });
    await db.put('areas', { ...(await db.get('areas', area.key))!, told });
  }
}

/** "I am done here." Everything has to be on the server first, or a seen item could end as หาไม่เจอ. */
export async function finish(user: User, roundNo: string, location: string): Promise<FinishAnswer> {
  while ((await waitingLines(user.userId)).length) await send(user);
  const answer = await api.post<FinishAnswer>(`/rounds/${roundNo}/areas/${location}/finish`, { phoneId: await phoneId() });
  const db = await phone();
  const area = await db.get('areas', areaKey(roundNo, location));
  if (area) await db.put('areas', { ...area, done: true, told: '0 true' });
  changed();
  return answer;
}

/** Sends now, when the signal comes back, when the page is looked at again, and every half minute in between. */
export function keepSending(user: User): () => void {
  // when it fails the reason stands in problem, and the next attempt comes by itself
  const go = () => { if (!document.hidden) send(user).catch(() => { }); };
  const timer = setInterval(go, EVERY);
  addEventListener('online', go);
  document.addEventListener('visibilitychange', go);
  go();
  return () => {
    clearInterval(timer);
    removeEventListener('online', go);
    document.removeEventListener('visibilitychange', go);
  };
}
