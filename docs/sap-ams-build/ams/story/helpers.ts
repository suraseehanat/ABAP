// What the story needs around the functions of AMS: the simulated SAP with its
// calendar, the clock, the people, and small steps for what happens outside the
// pages of this book: goods arrive, accounting gives a thing another SAP number.
import { LABEL_PHOTO, WHOLE_PHOTO, type User } from '../shared/types.ts';
import { loadUser } from '../server/auth.ts';
import { setNow } from '../server/clock.ts';
import type { Db } from '../server/db.ts';
import { addFile } from '../server/files.ts';
import { readCodes } from '../server/jobs/codes.ts';
import { sendRound } from '../server/jobs/sender.ts';
import { readAll } from '../server/jobs/sync.ts';
import { printTags } from '../server/labels.ts';
import { confirmPeriod, publishPeriod, readPosted } from '../server/jobs/values.ts';
import { picture } from './picture.ts';
import { addItem, addLink, itemId, type NewItem } from './seed.ts';

/** Presses a button of the simulated SAP (mock-sap/controls.mjs). */
export async function sim(what: string, body: object = {}) {
  const sap = process.env.SAP_URL ?? 'http://localhost:8000';
  const answer = await fetch(`${sap}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) }).catch(() => {
    throw new Error(`The simulated SAP does not answer at ${sap}. Start it in another window: npm run mock-sap`);
  });
  if (!answer.ok) throw new Error(`The simulated SAP refuses /sim/${what}: ${await answer.text()}`);
}

/** at('2027-02-15 15:05'): from here on it is this moment in Thailand. */
export const at = (moment: string) => setNow(`${moment.replace(' ', 'T')}:00+07:00`);

export type People = Record<string, User>;
/** Everybody with the roles of today, by login name: p['weld.keeper']. */
export async function people(db: Db): Promise<People> {
  const names = await db.q('select user_id from ams_user');
  return Object.fromEntries(await Promise.all(names.map(async n => [n.user_id, await loadUser(db, n.user_id)])));
}

function succeeded({ error }: { error: string | null }) {
  if (error) throw new Error(`A reading of the story failed: ${error}`);
}
/** One morning at 05:00, in the order of server/jobs/scheduler.ts: SAP is read, then the
 *  queue is sent. The story leaves out the mornings on which nothing has changed. */
export async function morning(db: Db, day: string) {
  await sim('day', { date: day });
  at(`${day} 05:00`);
  succeeded(await readAll(db));
  succeeded(await readCodes(db));
  await sendRound(db);
}
/** The sender at a quarter of an hour. */
export async function round(db: Db, moment: string) {
  at(moment);
  await sendRound(db);
}

/** Depreciation of a month by asset class, as accounting reads it from the report of the run. */
export type Run = [building: number, machines: number, vehicles: number, computers: number, lowValue: number];
const CLASSES = ['00001100', '00002000', '00003100', '00003200', '00005000'];
/** Accounting confirms a period, AMS reads its posted values and compares, accounting publishes. */
export async function closeMonth(db: Db, by: User, moment: string, [year, period]: [number, number], run: Run) {
  await sim('day', { date: moment.slice(0, 10) });
  at(moment);
  const key = { company: '1000', year, period };
  await confirmPeriod(db, by, key, Object.fromEntries(CLASSES.map((c, i) => [c, String(run[i])])));
  succeeded(await readPosted(db, key));
  await publishPeriod(db, key);
}

/** The next request gets this number. The requests in between are not part of the story. */
export const nextRequest = (db: Db, no: number) => db.q(`select setval('ams_request_no', $1)`, [no - 1]);

/** A photo of a thing in the story, with its label and its serial
 *  number on it. It belongs to the thing or to a request. */
export async function photo(db: Db, by: User, n: number, file: { kind: string; requestNo?: string }, close = false) {
  const label = await db.one('select tag_no as tag, serial_no as serial from ams_item where item_id = $1', [itemId(n)]);
  await addFile(db, { ...file, itemId: file.requestNo ? null : itemId(n) }, 'image/png', picture({ ...label, close }), by.userId);
}

/** The label is on the thing. Two photos say so: the whole thing, and the label from near. */
export async function stickOn(db: Db, by: User, n: number) {
  await photo(db, by, n, { kind: WHOLE_PHOTO });
  await photo(db, by, n, { kind: LABEL_PHOTO.stuck }, true);
}
/** Goods arrive: the keeper prints the label, sticks it on, enters the thing and
 *  takes two photos. The page for this work (รับของใหม่) is not part of this book. */
export async function arrives(db: Db, by: User, moment: string, item: Omit<NewItem, 'received' | 'from'>) {
  const received = moment.slice(0, 10);
  at(moment);
  await printTags(db, by, [item.tag], 'ใบแรก');
  await db.tx(t => addItem(t, { ...item, received, from: received }));
  await stickOn(db, by, item.n);
}

/** Accounting confirms in AMS that a thing has another SAP
 *  number from a day on. The thing itself stays what it is. */
export const changeNumber = (db: Db, n: number, asset: string, from: string, reason: string) => db.tx(async t => {
  await t.q(`update ams_sap_link set valid_to = $2::date - 1 where item_id = $1 and valid_to is null`, [itemId(n), from]);
  await addLink(t, n, asset, from, reason);
});
