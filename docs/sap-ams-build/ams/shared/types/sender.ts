// The queue to SAP, the times without sending, and what does not agree with SAP.
import type { AssetKey } from './basics.ts';

export type OutboxStatus = 'รอส่ง' | 'ส่งแล้ว' | 'SAP ไม่รับ' | 'ยกเลิก';
/** One message, named by the item that uses the number. */
export interface OutboxLine extends AssetKey {
  messageId: number; kind: string; effectiveOn: string; requestNo: string | null; payload: Record<string, string | null>;
  status: OutboxStatus; tries: number; createdAt: string; sentAt: string | null;
  sapMsg: string | null; lastError: string | null;
  // items: how many use the number
  itemName: string; tagNo: string | null; itemId: string | null; items: number;
  // an older message of the same number that has to go first
  waitsFor: number | null;
  heldBy: 'freeze' | 'day' | null;                    // not sent now: a freeze, or its day has not come
  late: boolean;                                      // it waits and nothing holds it
}
export interface OutboxPage {
  rows: OutboxLine[]; total: number; pageSize: number; counts: Partial<Record<OutboxStatus, number>>;
  // standsStill: the sender missed its last round
  lastRound: string | null; nextRound: string; standsStill: boolean;
  freezes: Freeze[];
}
/** The page of one message. origin: what made it. openFrom: the first day of the open year. */
export interface OutboxMessage extends OutboxLine {
  origin: { requestNo: string | null; conflictId: number | null; roundNo: string | null; by: string | null };
  openFrom: string; today: string; mayAct: boolean;
}
/** What SAP has now in the fields of a message. live = false: these are the values of the last
 *  reading. error says why, with a code of shared/messages.ts: SAP was silent, or it refused. */
export interface InSap {
  live: boolean; error: string | null; readAt: string | null; values: Record<string, string | null>;
}

export const FREEZE_REASONS = [
  'รันค่าเสื่อม', 'ยกยอด', 'ปิดปี', 'user ที่ใช้เชื่อมมีปัญหา',
  'SAP หยุดหรือย้ายโปรแกรม', 'ช่วงเปิดใช้ AMS',
] as const;
/** active: nothing is sent now. closes: the year that may
 *  be closed with this freeze, only for the reason ปิดปี. */
export interface Freeze {
  freezeId: number; companyCode: string; reason: string; startsAt: string; releasedAt: string | null;
  releasedBy: string | null; active: boolean; closes: number | null;
}

export type ConflictAbout = 'ที่ตั้ง' | 'ผู้ถือครอง' | 'เลขป้าย' | 'Serial number';
export type ConflictStatus = 'รอดูของ' | 'รอตัดสิน' | 'ปิดแล้ว';
/** What somebody saw at the thing: at which of the two places
 *  it stands and its label, or the number that is on it. */
export interface Seen { place?: 'AMS' | 'SAP'; tag?: string; serialNo?: string }
/** One question about one item. Location and room are one question, although they are two fields. */
export interface ConflictCase {
  conflictId: number; about: ConflictAbout; itemId: string; itemName: string; tagNo: string | null; asset: AssetKey | null;
  ams: string | null; amsSince: string | null; requestNo: string | null;
  // sapBefore: only when somebody changed it in SAP
  sap: string | null; sapBefore: string | null; readAt: string | null;
  foundAt: string; status: ConflictStatus; decision: string | null; decidedBy: string | null;
  seen: { value: string | null; by: string; at: string } | null; fits: 'AMS' | 'SAP' | null; photos: number[];
  // sending: the message the decision made
  sending: OutboxStatus | null; equal: boolean;
  who: string; mine: boolean;                         // who looks and decides, and is it the one who asks
}
export const SEEN_PHOTO = 'รูปจากการไปดูของ';
