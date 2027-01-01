// Counting: what a phone takes along and sends back, and the page of the round.
import type { AssetKey, Spot } from './basics.ts';
import type { ItemStatus } from './items.ts';
import type { OutboxStatus } from './sender.ts';

export type CountResult = 'ตรง' | 'ผิดที่' | 'หาไม่เจอ' | 'นอกทะเบียน';
export type RoundStatus = 'เตรียม' | 'กำลังนับ' | 'ตามของ' | 'ปิดแล้ว';

// ---------- the phone
/** What the page of a counter starts with, and the missing items a holder can answer for with a photo. */
export interface MyCount { rounds: MyRound[]; held: HeldItem[] }
export interface MyRound {
  roundNo: string; plantName: string; status: RoundStatus;
  areas: { location: string; name: string; finishedAt: string | null }[];
}
export interface HeldItem {
  lineId: string; roundNo: string; name: string; tagNo: string | null; serialNo: string | null; photos: number;
}

/** The locked list. It has everything a phone needs to show a result without a network, and no amounts. */
export interface CountList {
  roundNo: string; plant: string; status: RoundStatus; lockedAt: string;
  serverTime: string;                                 // the phone compares its own clock with this
  areas: CountListArea[]; items: CountListItem[];
  finds: CountFind[];                                 // things without a label that nobody has explained yet
}
export interface CountListArea { location: string; name: string; rooms: string[]; mine: boolean; finishedAt: string | null }
export interface CountListItem extends Spot {
  itemId: string; tagNo: string | null; name: string; serialNo: string | null; holderNo: string | null;
  itemStatus: ItemStatus; roomMatters: boolean; seen: boolean;
}
export interface CountFind extends Spot { lineId: string; note: string | null }

/** What the phone sends for one scan. The server decides the
 *  result. recountOf: this line takes the place of that one. */
export interface CountScan extends Spot {
  lineId: string; roundNo: string; itemId: string | null; tagNo: string | null; countedAt: string;
  condition: 'ใช้งานอยู่' | 'ไม่ได้ใช้' | 'ชำรุด' | null; method: 'สแกน' | 'รูป' | 'เอกสาร' | null;
  note?: string; recountOf?: string | null;
}
/** The answer for one line: the result, or the code of the reason why the server did not take it. */
export interface CountAnswer { lineId: string; result?: CountResult; hint?: string | null; refused?: string }
export interface PhoneReport { phoneId: string; location: string; waiting: number; done: boolean }
/** Somebody who still counts in an area, or whose phones still hold lines or photos of it.
 *  pressed: he is done, and the area ends by itself when the last of them has arrived. */
export interface PhoneAtWork {
  name: string; phones: number; waiting: number; heardAt: string; pressed: boolean;
}
/** unheard: other counters of the area. Their phones have never
 *  said anything about it, so nobody knows what they hold. */
export interface FinishAnswer { finished: boolean; waitingFor: PhoneAtWork[]; unheard: string[] }
/** Kinds of files that belong to a line of a count. */
export const COUNT_FILE = {
  seen: 'รูปจากการนับ', holder: 'รูปจากผู้ถือครอง', paper: 'เอกสารยืนยัน', returned: 'หลักฐานคืนเจ้าของ',
};

// ---------- the round
export interface NewRound { plant: string; roundNo?: string; areas: { location: string; counters: string[] }[] }
/** What the form for a new round offers. */
export interface RoundSetup {
  plants: { plant: string; name: string }[]; areas: { location: string; name: string; items: number }[];
  people: { userId: string; name: string }[];
}
export interface RoundRow {
  roundNo: string; plant: string; plantName: string; status: RoundStatus; expected: number;
  openedAt: string; lockedAt: string | null; closedAt: string | null;
}
export interface RoundView extends RoundRow {
  areas: RoundArea[]; totals: Record<CountResult, number>; follow: CountFollow[]; missing: RoundMissing;
  openRequests: number;                               // to be cleared before the lock
}
export interface RoundArea {
  location: string; name: string; counters: string[]; counterNames: string[];
  expected: number; counted: number; totals: Record<CountResult, number>;
  finishedAt: string | null; atWork: PhoneAtWork[];
  signedBy: string | null; signedAt: string | null;
  // who has to sign, and whether that is the user who asks
  head: string | null; maySign?: boolean;
}
/** The three conditions for closing, each with what is still
 *  missing, and the phones that could still send something. */
export interface RoundMissing {
  noResult: number; open: number; unsigned: string[]; phones: (PhoneAtWork & { location: string })[];
}
/** A line that needs an answer: who follows it, what has
 *  happened, and what settled it (null = still open). */
export interface CountFollow {
  lineId: string; itemId: string | null; tagNo: string | null; name: string; result: CountResult;
  serialNo: string | null;                            // the photo of the holder has to show it
  why: string | null;                                 // somebody has to look, although the result may be ตรง
  want: Spot | null; found: Spot;
  who: string; keeperOf: { plant: string; location: string } | null;      // null = accounting follows it
  due: string | null; answer: string | null;
  request: { requestNo: string; status: string; approved: boolean } | null;
  notes: { note: string; by: string; at: string }[];
  // by: the id of the user who added it, mine: that is the one who asks
  files: { fileId: number; kind: string; mime: string; by: string; mine?: boolean }[];
  mine?: boolean;                                     // the user who asks may do something about it
}
/** Everything that was seen of one item or one find, the line that counts first. */
export interface CountThing {
  itemId: string | null; tagNo: string | null; name: string; want: Spot | null; itemStatus: string | null;
  lines: CountLine[]; photos: number;
}
export interface CountLine extends CountScan { result: CountResult; countedBy: string; receivedAt: string; name: string | null }
/** The counting date of one SAP number. day is empty when
 *  nobody really saw an item of it: then nothing is sent. */
export interface CountDate extends AssetKey {
  itemId: string; name: string; items: number; day: string | null;
  status: OutboxStatus | null; messageId: number | null; sapMsg: string | null; lastError: string | null;
}
