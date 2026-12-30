// What the phone keeps until the server has it. A line is written here first, and only then the screen says it is counted.
import { openDB, type DBSchema, type IDBPDatabase } from 'idb';
import type { CountList, CountResult, CountScan } from '../../shared/types.ts';
import { ApiError } from '../api.ts';

/** clockOff: how many milliseconds the phone is ahead of the server. */
export interface KeptList extends CountList { clockOff: number }
/** A line on the phone. result is what the phone thinks, until the answer of the server takes its place. */
export interface KeptLine extends CountScan {
  userId: string; name: string; state: 'waiting' | 'sent' | 'refused';
  result: CountResult; hint: string | null; refused?: string;
}
export interface KeptPhoto { photoId: string; lineId: string; userId: string; kind: string; photo: Blob; refused?: string }
/** Where the counter stands in an area, so that a reload brings him back to the same room. walked: rooms he went through once.
 *  told: what the server heard last about this area. */
export interface KeptArea {
  key: string; roundNo: string; location: string; userId: string;
  room?: string; walked: string[]; done: boolean; told: string;
}

interface Phone extends DBSchema {
  lists: { key: string; value: KeptList };
  lines: { key: string; value: KeptLine };
  photos: { key: string; value: KeptPhoto };
  areas: { key: string; value: KeptArea };
  own: { key: string; value: any };                   // the number of this phone, and the last answer of /count
}
let open: Promise<IDBPDatabase<Phone>> | undefined;

export const phone = () => open ??= openDB<Phone>('ams-count', 1, {
  upgrade(db) {
    db.createObjectStore('lists', { keyPath: 'roundNo' });
    db.createObjectStore('lines', { keyPath: 'lineId' });
    db.createObjectStore('photos', { keyPath: 'photoId' });
    db.createObjectStore('areas', { keyPath: 'key' });
    db.createObjectStore('own');
  },
  terminated: () => { open = undefined; },            // an iPhone may cut the connection while the page sleeps: open it again
});

const CHANGED = 'ams-phone';
export const changed = () => dispatchEvent(new Event(CHANGED));
export function onChange(look: () => void) {
  addEventListener(CHANGED, look);
  return () => removeEventListener(CHANGED, look);
}
const full = () => { throw new ApiError('phone_full'); };

/** Stores a line, with its photo when there is one. "strict" waits until it is on the disk, not only on its way there. */
export async function keepLine(line: KeptLine, photo?: Blob) {
  const store = async () => {
    const tx = (await phone()).transaction(['lines', 'photos'], 'readwrite', { durability: 'strict' });
    tx.objectStore('lines').put(line);
    if (photo) tx.objectStore('photos').put(toKeep(line, photo, COUNTED));
    await tx.done;
  };
  await store().catch(full);
  changed();
}
type Owner = Pick<KeptLine, 'lineId' | 'userId'>;
const COUNTED = 'รูปจากการนับ';
const toKeep = ({ lineId, userId }: Owner, photo: Blob, kind: string): KeptPhoto =>
  ({ photoId: crypto.randomUUID(), lineId, userId, kind, photo });
export async function keepPhoto(line: Owner, photo: Blob, kind = COUNTED) {
  await (await phone()).put('photos', toKeep(line, photo, kind)).catch(full);
  changed();
}

export const areaKey = (no: string, location: string) => `${no} ${location}`;
export const newArea = (no: string, location: string, userId: string): KeptArea =>
  ({ key: areaKey(no, location), roundNo: no, location, userId, walked: [], done: false, told: '' });
export async function keepArea(area: KeptArea) {
  await (await phone()).put('areas', area);
  changed();
}

/** The number of this phone, made once. Two phones of one counter are two phones. */
export async function phoneId(): Promise<string> {
  const db = await phone();
  const known = await db.get('own', 'phoneId');
  if (known) return known;
  const id = crypto.randomUUID();
  await db.put('own', id, 'phoneId');
  return id;
}

/** Throws away lines and photos the server refused. Only the counter can decide that, after he has read why. */
export async function dropRefused(ids: string[]) {
  const tx = (await phone()).transaction(['lines', 'photos'], 'readwrite');
  for (const id of ids) tx.objectStore('lines').delete(id);
  for (const p of await tx.objectStore('photos').getAll()) {
    if (ids.includes(p.photoId) || ids.includes(p.lineId)) tx.objectStore('photos').delete(p.photoId);
  }
  await tx.done;
  changed();
}
