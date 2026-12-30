// The rules of a count that the phone and the server share. Without a network the phone shows the result by these rules,
// later the server decides again by the same ones.
import type { CountResult } from './types.ts';

export interface Spot {
  location: string | null;
  room: string | null;
}

/** Must an item stand in its very room? Not when it has none, and not when many items share one SAP number: a chair is
 *  carried to the next room every day, nobody wants fifty questions about that. Decided once, when the list is locked. */
export const roomMatters = (room: string | null, itemsOfTheNumber: number) => room !== null && itemsOfTheNumber < 2;

/** The result for something that was seen. want is its row in the locked list, undefined when it is not on the list.
 *  Without a place somebody has checked a photo or a paper: the item exists, and there is nothing to compare. */
export function judge(want: (Spot & { roomMatters: boolean }) | undefined, seen: Spot): CountResult {
  if (!want) return 'นอกทะเบียน';
  if (seen.location === null) return 'ตรง';
  return seen.location === want.location && (!want.roomMatters || seen.room === want.room) ? 'ตรง' : 'ผิดที่';
}

/** Buildings have a label (group BD) but nobody walks around to count them. */
export const isBuilding = (tagNo: string | null) => !!tagNo?.startsWith('TC-BD-');

/** A phone may be wrong by this much. More, and the times of two counters cannot be put in order any more. */
export const CLOCK_LIMIT = 5 * 60_000;
