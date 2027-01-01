// Requests: a move, a handover, a retirement.
import type { Place } from './basics.ts';
import type { Item } from './items.ts';

export type RequestStatus = 'ร่าง' | 'รออนุมัติ' | 'รอบัญชี' | 'เสร็จ' | 'ไม่อนุมัติ' | 'ยกเลิก';
/** What can be asked for in AMS. A new cost center is asked for in accounting. */
export type Asking = 'ย้ายที่' | 'ส่งมอบ' | 'ตัดออก';
export type RequestType = Asking | 'เปลี่ยน cost center';
// the reason of a retirement starts with one of these words
export const RETIRE_CAUSES = ['ขาย', 'ทำลาย', 'หาย'];

/** Without a location the items stay where they are and only change hands. */
export type Destination = Partial<Place> & { holderNo?: string | null };
export interface NewRequest {
  type: Asking; reason: string; itemIds: string[]; to?: Destination; plannedOn?: string | null;
}
/** An item somebody wants to ask for. obstacles: a message
 *  code for each kind of request that is not possible now. */
export interface AskItem {
  item: Item; at: Place & { holderNo: string | null }; openRequest: string | null;
  obstacles: Partial<Record<Asking, string>>;
}
export interface Person { employeeNo: string; name: string }

/** A request as the pages show it: with names, where every item came from, and its newest photo. */
export interface RequestView {
  requestNo: string; type: RequestType; status: RequestStatus; reason: string;
  requestedBy: string; requestedName: string; requestedOn: string; plannedOn: string | null;
  approvedBy: string | null; approvedOn: string | null; confirmedBy: string | null; confirmedAt: string | null;
  to: Destination; toHolderName: string | null; movedOn: string | null;
  items: (Item & { from: Holding; photo: number | null })[];
  numbers: RetireNumber[]; posting: { sapDocNo: string | null; effectiveOn: string } | null;
  steps: RequestStep[]; waitingFor: string | null;    // who has to do something now, in words
  mayApprove: boolean; mayConfirm: boolean; mayCancel: boolean; mayPost: boolean;
  // the day on the server: a phone with a wrong clock must not date a move
  today: string;
}
export interface Holding extends Place { holderNo: string | null; holderName: string | null }
export interface RequestStep {
  title: string; who: string | null; at: string | null; state: 'done' | 'now' | 'next' | 'stopped'; note?: string | null;
}
/** A SAP number that is to be retired: 5 of the 50 pieces it
 *  stands for. apc only for people who may see amounts. */
export interface RetireNumber { assetNo: string; subNo: string; items: number; quantity: string | null; apc?: string }
