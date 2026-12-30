// What travels between the server and the screens. Fields a user may not see are missing, not empty.
export type Role = 'ผู้ถือครอง' | 'ผู้ดูแลพื้นที่' | 'หัวหน้าแผนก' | 'บัญชีสินทรัพย์' | 'ผู้ดูแลระบบ AMS' | 'ผู้ตรวจสอบ';
export interface UserRole { role: Role; company_code: string | null; plant: string | null; location: string | null; cost_center: string | null }
export interface User { userId: string; name: string; employeeNo: string | null; roles: UserRole[] }

export type ItemStatus = 'ยังไม่ส่งมอบ' | 'พร้อมใช้' | 'ส่งซ่อม' | 'ให้ยืม' | 'หาไม่เจอ' | 'รอตัดออก' | 'ตัดออกแล้ว';
export interface Place { plant: string; location: string | null; room: string | null }
export interface Item extends Place {
  itemId: string; tagNo: string | null; name: string; status: ItemStatus; keeper: string;     // keeper: name of the area keeper
  parentItemId?: string | null; category?: string | null; serialNo?: string | null; holderNo?: string | null;
  receivedOn?: string | null; readyOn?: string | null; warrantyEnd?: string | null;
  sap?: SapAsset | null;                              // null = no SAP number yet
  accountStatus?: string;                             // the accounting status AMS works out
  openRequest?: { requestNo: string; type: string; status: string } | null;
  conflicts?: Conflict[];
}
export interface AssetKey { companyCode: string; assetNo: string; subNo: string }
export interface SapAsset extends AssetKey, Place {
  assetClass: string; description: string; costCenter: string | null; holderNo: string | null;
  tagNo: string | null; serialNo: string | null; quantity: string | null;
  firstAcqDate: string | null; deactivationDate: string | null; completeness: number | null;
  readAt: string;
  values?: SapValue[];                                // only for people who may see amounts
}
export interface SapValue { area: string; valueType: 'posted' | 'plan'; valueDate: string; apc: string; nbv: string; periodDep: string | null; readAt: string }

export type RequestType = 'ย้ายที่' | 'ส่งมอบ';
export type RequestStatus = 'ร่าง' | 'รออนุมัติ' | 'รอบัญชี' | 'เสร็จ' | 'ไม่อนุมัติ' | 'ยกเลิก';
export interface MoveRequest {
  requestNo: string; type: string; status: RequestStatus; reason: string; to: Partial<Place> & { holderNo?: string | null };
  requestedBy: string; requestedOn: string; approvedBy: string | null; approvedOn: string | null; confirmedBy: string | null; confirmedAt: string | null;
  items: Item[]; waitingFor: string | null;           // who has to do something now, in words
  mayApprove: boolean; mayConfirm: boolean; mayCancel: boolean;
}

export type OutboxStatus = 'รอส่ง' | 'ส่งแล้ว' | 'SAP ไม่รับ' | 'ยกเลิก';
export interface OutboxRow extends AssetKey {
  messageId: number; kind: string; effectiveOn: string; requestNo: string | null; payload: Record<string, string | null>;
  status: OutboxStatus; tries: number; createdAt: string; sentAt: string | null; sapMsg: string | null; lastError: string | null;
  itemName: string; tagNo: string | null;
}
export interface SyncRun { runId: number; startedAt: string; finishedAt: string | null; mode: string; readCount: number | null; changedCount: number | null; error: string | null }
export interface Conflict {
  conflictId: number; itemId: string; itemName: string; tagNo: string | null; field: string; amsValue: string | null; sapValue: string | null; foundAt: string;
  seenValue: string | null; seenBy: string | null; seenAt: string | null; status: 'รอดูของ' | 'รอตัดสิน' | 'ปิดแล้ว'; decision: string | null; decidedBy: string | null; mayDecide: boolean;
}

export type CountResult = 'ตรง' | 'ผิดที่' | 'หาไม่เจอ' | 'นอกทะเบียน';
export type RoundStatus = 'เตรียม' | 'กำลังนับ' | 'ตามของ' | 'ปิดแล้ว';
export interface CountArea { location: string; name: string; counters: string[]; expected: number; counted: number; finishedAt: string | null; signedBy: string | null; signedAt: string | null }
export interface CountRound { roundNo: string; plant: string; status: RoundStatus; openedAt: string; lockedAt: string | null; closedAt: string | null; areas: CountArea[]; totals: Record<CountResult, number>; expected: number }
/** One line of the list a counter takes along. It holds no amounts. */
export interface ExpectedItem { itemId: string; tagNo: string | null; name: string; location: string | null; room: string | null; holderNo: string | null }
/** What the phone sends for one scan. The server decides the result. */
export interface CountScan {
  lineId: string; roundNo: string; itemId: string | null; tagNo: string | null; location: string | null; room: string | null;
  condition: 'ใช้งานอยู่' | 'ไม่ได้ใช้' | 'ชำรุด' | null; method: 'สแกน' | 'รูป' | 'เอกสาร' | null; note?: string; countedAt: string; recountOf?: string | null;
}
export interface CountLine extends CountScan { result: CountResult; countedBy: string; receivedAt: string; name: string | null }
