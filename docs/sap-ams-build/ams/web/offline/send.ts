// Brings the lines from the phone to the server in the order they were counted, and the photos when no line is waiting.
// The browser cannot be trusted to do this while the page is closed (an iPhone never does), so the open page does it.
import type { CountAnswer, CountScan, FinishAnswer, User } from '../../shared/types.ts';
import { api, ApiError } from '../api.ts';
import { areaKey, changed, lastUser, phone, phoneId, type KeptLine, type KeptPhoto } from './store.ts';

const MANY = 50, EVERY = 30_000;
let running: Promise<void> | undefined;
/** Why the last attempt stopped, as a message code. Empty when everything went well. */
export let problem = '';

/** One attempt at a time. Whoever asks while one is running waits for the same one. */
export const send = (user: User): Promise<void> => running ??= attempt(user).finally(() => { running = undefined; changed(); });

async function attempt(user: User) {
  try {
    await tell(user);
    // a new line goes before the next photo, and after everything else somebody may have counted on
    while (await sendLines(user) || await sendOnePhoto(user) || await tell(user)) {
      problem = '';
      changed();
    }
    problem = '';
  } catch (e) {
    problem = e instanceof ApiError ? e.code : 'server';
    throw e;
  }
}
/** The server takes the name from the cookie. When somebody else has logged on in the meantime, here or in another tab,
 *  the lines wait for their owner. */
function mustBe(user: User) {
  if (lastUser()?.userId !== user.userId) throw new ApiError('login_needed', 401);
}

/** All lines on this phone that the server does not have yet, also those of others, in the order they were counted. */
async function waitingLines(): Promise<KeptLine[]> {
  const lines = await (await phone()).getAll('lines');
  return lines.filter(l => l.state === 'waiting').sort((a, b) => a.countedAt.localeCompare(b.countedAt));
}
const waitingOf = async (user: User) => (await waitingLines()).filter(l => l.userId === user.userId);

/** Sends some lines and stores the answers. Returns false when no line is waiting. */
async function sendLines(user: User): Promise<boolean> {
  const all = await waitingOf(user);
  if (!all.length) return false;
  const lines = all.filter(l => l.roundNo === all[0].roundNo).slice(0, MANY);
  mustBe(user);
  const answers = await ask(lines);
  const tx = (await phone()).transaction('lines', 'readwrite');
  for (const line of lines) tx.store.put(withAnswer(line, answers.find(a => a.lineId === line.lineId)));
  await tx.done;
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
/** AMS itself has said no, with a code, for example round_closed: trying again would get the same answer. A firewall or the web
 *  server in front of AMS may say no as well (429, 403), but it gives no code of ours, and the next attempt may get through. */
const isFinal = (e: unknown): e is ApiError =>
  e instanceof ApiError && e.code !== 'server' && e.status >= 400 && e.status < 500 && e.status !== 401;
const toScan = ({ userId, userName, name, state, result, hint, refused, ...scan }: KeptLine): CountScan => scan;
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
  mustBe(user);
  try {                                               // the key says that it is the same photo again
    await api.upload(`/lines/${p.lineId}/files?kind=${encodeURIComponent(p.kind)}&key=${p.photoId}`, p.photo);
    await db.delete('photos', p.photoId);
  } catch (e) {
    if (!isFinal(e)) throw e;
    await db.put('photos', { ...p, refused: e.code });
  }
  return true;
}

/** Tells the server which areas this phone works in and how much it still holds. A line counts until its photo has arrived as
 *  well, and lines of the person who used the phone before count too. Returns false when nothing has changed. */
async function tell(user: User): Promise<boolean> {
  const db = await phone();
  const photos = (await db.getAll('photos')).filter(p => !p.refused).map(p => p.lineId);
  const held = (await db.getAll('lines')).filter(l => l.state === 'waiting' || (l.state === 'sent' && photos.includes(l.lineId)));
  let news = false;
  for (const area of (await db.getAll('areas')).filter(a => a.userId === user.userId)) {
    const { roundNo, location, done } = area;
    const waiting = held.filter(l => l.roundNo === roundNo && l.location === location).length;
    const told = `${waiting} ${done}`;
    if (told === area.told) continue;
    mustBe(user);
    await api.post(`/rounds/${roundNo}/phone`, { phoneId: await phoneId(), location, waiting, done }).catch(e => {
      if (!isFinal(e)) throw e;                       // a round that is closed no longer wants to know
    });
    await db.put('areas', { ...(await db.get('areas', area.key))!, told });
    news = true;
  }
  return news;
}

/** "I am done here." Every line has to be on the server first, or a seen item could end as หาไม่เจอ. */
export async function finish(user: User, roundNo: string, location: string): Promise<FinishAnswer> {
  while ((await waitingOf(user)).length) await send(user);
  const left = (await waitingLines()).filter(l => l.roundNo === roundNo && l.location === location);
  if (left.length) throw new ApiError('count_others_wait');
  mustBe(user);
  const answer = await api.post<FinishAnswer>(`/rounds/${roundNo}/areas/${location}/finish`, { phoneId: await phoneId() });
  const db = await phone();
  const area = await db.get('areas', areaKey(roundNo, location, user.userId));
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
    running = undefined;                              // what still runs was for the user before
    removeEventListener('online', go);
    document.removeEventListener('visibilitychange', go);
  };
}
