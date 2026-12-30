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

// ---------- items: lists, the page of one item, codes for pickers
/** GET /api/places: only codes that may be chosen today. */
export interface Places {
  plants: { plant: string; name: string }[];
  locations: { plant: string; location: string; name: string; rooms: string[] }[];
  categories: string[];
}
export interface Todo { title: string; count: number; path: string; urgent: boolean }
/** A SAP number an item uses or used. items = how many items share it today. */
export interface SapNumber extends AssetKey { validFrom: string; validTo: string | null; items: number }
/** One item as its page shows it. For people who may only see the name, everything after may is missing. */
export interface ItemPage extends Item {
  photo: number | null;                               // newest photo of the whole machine
  may: { see: boolean; money: boolean; correct: boolean; attach: boolean; move: boolean; handOver: boolean; writeOff: boolean };
  number?: SapNumber | null;                          // the newest one, also after it was closed
  related?: { itemId: string; name: string; tagNo: string | null }[];
  costCenterName?: string | null;
  sending?: OutboxStatus | null;                      // the oldest message to SAP that is still open
}
export interface ItemList { items: (Item & { number: SapNumber | null })[]; total: number; pageSize: number; value?: ValueTotal | null }
/** One sum over SAP numbers, with everything a reader needs to find it again in SAP. */
export interface ValueTotal { companyCode: string; area: string; valueType: 'posted' | 'plan'; valueDate: string; readAt: string; numbers: number; nbv: string }
export interface ItemValues { number: SapNumber | null; values: SapValue[] }
export interface ItemFile { fileId: number; kind: string; takenOn: string | null; docNo: string | null; docDate: string | null; mime: string; addedBy: string; addedAt: string }
/** One line of the history. The screen turns it into a sentence (web/pages/items/history.ts). */
export interface HistoryLine {
  kind: string; on: string; at: string | null; field: string | null; from: string | null; to: string | null;
  ref: string | null; note: string | null; amount?: string | null; by: string | null; source: 'AMS' | 'SAP';
}

// ---------- requests
export type Asking = RequestType | 'ตัดออก';          // what can be asked for in AMS, a new cost center is asked for in accounting
export const RETIRE_CAUSES = ['ขาย', 'ทำลาย', 'หาย'];  // the reason of such a request starts with one of these words
export interface NewRequest { type: Asking; reason: string; itemIds: string[]; to?: Partial<Place> & { holderNo?: string | null }; plannedOn?: string | null }
export interface Holding extends Place { holderNo: string | null; holderName: string | null }
/** An item somebody wants to ask for. obstacles: a message code for each kind of request that is not possible now. */
export interface AskItem { item: Item; at: Place & { holderNo: string | null }; openRequest: string | null; obstacles: Partial<Record<Asking, string>> }
export interface RequestStep { title: string; who: string | null; at: string | null; state: 'done' | 'now' | 'next' | 'stopped'; note?: string | null }
/** A SAP number that is to be retired: 5 of the 50 pieces it stands for. apc only for people who may see amounts. */
export interface RetireNumber { assetNo: string; subNo: string; items: number; quantity: string | null; apc?: string }
/** A request as the pages show it: with names, where every item came from, and its newest photo. */
export interface RequestView extends MoveRequest {
  items: (Item & { from: Holding; photo: number | null })[]; toHolderName: string | null; requestedName: string;
  plannedOn: string | null; movedOn: string | null; steps: RequestStep[]; mayPost: boolean;
  numbers: RetireNumber[]; posting: { sapDocNo: string | null; effectiveOn: string } | null;
  today: string;                                      // the day on the server: a phone with a wrong clock must not date a move
}
export interface Person { employeeNo: string; name: string }

// ---------- labels
export const TAG_GROUPS: Record<string, string> = { MC: 'เครื่องจักร', IT: 'คอมพิวเตอร์และอุปกรณ์', FN: 'เฟอร์นิเจอร์', VH: 'ยานพาหนะ', BD: 'อาคาร' };
export type PrintReason = 'ใบแรก' | 'ไหม้' | 'หลุด';
/** One tag number with its newest copy. name is empty until the thing itself is in AMS. */
export interface TagRow {
  tagNo: string; reservedFor: string; itemId: string | null; name: string | null; location: string | null; room: string | null;
  hasSerial: boolean;                                 // only whether there is one: the user has to read it from the machine
  copyNo: number; reason: PrintReason | null; printedAt: string | null; photoOn: string | null;
  closedOn: string | null; closedReason: string | null;
  print: 'first' | 'again' | null;                    // what this user may print now, 'again' = the copy he made today
}
/** Kinds of photos in ams_file. A label counts as stuck on when there is a photo of it, not when it was printed. */
export const LABEL_PHOTO = { old: 'รูปป้ายเก่า', stuck: 'รูปป้าย' };

// ---------- count
/** One item of the list a phone takes along, with all it needs to show a result without a network. */
export interface CountListItem extends ExpectedItem { serialNo: string | null; itemStatus: ItemStatus; roomMatters: boolean; seen: boolean }
export interface CountListArea { location: string; name: string; rooms: string[]; mine: boolean; finishedAt: string | null }
export interface CountFind { lineId: string; note: string | null; location: string | null; room: string | null }
export interface CountList {
  roundNo: string; plant: string; status: RoundStatus; lockedAt: string;
  serverTime: string;                                 // the phone compares its own clock with this
  areas: CountListArea[]; items: CountListItem[]; finds: CountFind[];      // finds: things without a label that nobody has explained yet
}
/** The answer for one line: the result, or the code of the reason why the server did not take it. */
export interface CountAnswer { lineId: string; result?: CountResult; hint?: string | null; refused?: string }
export interface PhoneReport { phoneId: string; location: string; waiting: number; done: boolean }
export interface PhoneAtWork { name: string; waiting: number; heardAt: string }
export interface FinishAnswer { finished: boolean; waitingFor: PhoneAtWork[] }
/** What the page of a counter starts with, and the missing items a holder can answer for with a photo. */
export interface MyCount { rounds: MyRound[]; held: HeldItem[] }
export interface MyRound { roundNo: string; plantName: string; status: RoundStatus; areas: { location: string; name: string; finishedAt: string | null }[] }
export interface HeldItem { lineId: string; roundNo: string; name: string; tagNo: string | null; serialNo: string | null; photos: number }
/** Kinds of files that belong to a line of a count. */
export const COUNT_FILE = { seen: 'รูปจากการนับ', holder: 'รูปจากผู้ถือครอง', paper: 'เอกสารยืนยัน', returned: 'หลักฐานคืนเจ้าของ' };

export interface NewRound { plant: string; roundNo?: string; areas: { location: string; counters: string[] }[] }
export interface RoundSetup { plants: { plant: string; name: string }[]; areas: { location: string; name: string; items: number }[]; people: { userId: string; name: string }[] }
export interface RoundRow { roundNo: string; plant: string; plantName: string; status: RoundStatus; openedAt: string; lockedAt: string | null; closedAt: string | null; expected: number }
export interface RoundArea extends CountArea {
  counterNames: string[]; totals: Record<CountResult, number>; atWork: PhoneAtWork[];
  head: string | null; maySign?: boolean;             // who has to sign, and whether that is the user who asks
}
/** A line that is not ตรง: who follows it, what has happened, and what settled it (null = still open). */
export interface CountFollow {
  lineId: string; itemId: string | null; tagNo: string | null; name: string; result: CountResult;
  want: { location: string | null; room: string | null } | null; found: { location: string | null; room: string | null };
  who: string; due: string | null; answer: string | null;
  request: { requestNo: string; status: string; approved: boolean } | null;
  notes: { note: string; by: string; at: string }[]; files: { fileId: number; kind: string; mime: string }[];
  mine?: boolean;                                     // the user who asks may do something about it
}
/** The three conditions for closing, each with what is still missing. */
export interface RoundMissing { noResult: number; open: number; unsigned: string[] }
export interface RoundView extends CountRound {
  plantName: string; areas: RoundArea[]; follow: CountFollow[]; missing: RoundMissing;
  openRequests: number;                               // to be cleared before the lock
}
/** Everything that was seen of one item or one find, the line that counts first. */
export interface CountThing { itemId: string | null; tagNo: string | null; name: string; want: { location: string | null; room: string | null } | null; itemStatus: string | null; lines: CountLine[]; photos: number }
/** The counting date of one SAP number. day is empty when nobody really saw an item of it: then nothing is sent. */
export interface CountDate extends AssetKey { itemId: string; name: string; items: number; day: string | null; status: OutboxStatus | null; messageId: number | null; sapMsg: string | null; lastError: string | null }

// ---------- sync: what was read from SAP
/** about: which asset or period, empty when the run read the whole company. running: open, and not for so long that it has crashed. */
export interface SyncRunRow extends SyncRun { about: string | null; running: boolean }
/** Something that waits too long, and the role that has to do it. */
export interface Overdue { title: string; who: Role; path: string; count: number; since: string | null }
export interface SyncPage { runs: SyncRunRow[]; lastGood: string | null; stale: boolean; overdue: Overdue[] }
export const EVENT_KINDS = ['ทะเบียนใหม่', 'มีมูลค่า', 'ราคาทุนเปลี่ยน', 'กลับรายการซื้อ', 'จำนวนเปลี่ยน', 'ตัดออก', 'กลับรายการตัดออก',
  'cost center เปลี่ยน', 'ที่ตั้งเปลี่ยน', 'ผู้ถือครองเปลี่ยน', 'หาไม่เจอใน SAP', 'ข้อมูลอื่นเปลี่ยน'] as const;
export type EventKind = typeof EVENT_KINDS[number];
/** One thing that was different from the reading before. eventDate is the day SAP gives, foundAt the run that saw it. */
export interface SapEventRow extends AssetKey {
  eventId: number; foundAt: string; description: string; kind: EventKind; field: string | null; from: string | null; to: string | null;
  eventDate: string | null; amount?: string | null;   // missing for people who may not see amounts
  items: number; itemId: string | null;               // how many items use the number today, and which one when it is only one
  gone: boolean;                                      // retired in SAP since then
}
export interface SapEventList { events: SapEventRow[]; total: number; pageSize: number }

export type PeriodStatus = 'รออ่าน' | 'ยอดไม่ตรง' | 'รอเผยแพร่' | 'เผยแพร่แล้ว';
/** Depreciation of one asset class in one period: what SAP has posted beside what accounting has confirmed. */
export interface PeriodLine { assetClass: string; assets: number; read: string; confirmed: string; difference: string }
export interface PeriodKey { company: string; year: number; period: number }
export interface PeriodView extends PeriodKey {
  area: string; valueDate: string; status: PeriodStatus; confirmedBy: string; confirmedAt: string;
  readAt: string | null; publishedAt: string | null; run: SyncRunRow | null; lines: PeriodLine[];     // run: the newest reading of the period
}
/** next: the period that comes after the last confirmed one, and the day from which it can be confirmed. */
export interface PeriodPage { periods: PeriodView[]; next: PeriodKey & { from: string; open: boolean }; classes: string[] }

export type CodeStatus = 'ใหม่ รอเปิดใช้' | 'ใช้อยู่' | 'ปิดไม่ให้เลือก';
export interface PlantCode { plant: string; name: string; status: CodeStatus }
export interface LocationCode { plant: string; location: string; name: string; status: CodeStatus; items: number }
export interface CostCenterCode { controllingArea: string; costCenter: string; name: string; status: CodeStatus }
export interface CodePage {
  lastRun: SyncRunRow | null; plants: PlantCode[]; locations: LocationCode[]; costCenters: CostCenterCode[];
  renamed: { code: string; from: string; to: string }[];                                                // by the newest run
}
export interface Room { plant: string; location: string; room: string; items: number }

// ---------- sender: the queue to SAP, the times without sending, and what does not agree with SAP
/** One message. items: how many items use the number. waitsFor: an older message of the same number that has to go first.
 *  heldBy: it is not sent now because of a freeze, or because its day has not come. late: it waits and nothing holds it. */
export interface OutboxLine extends OutboxRow {
  itemId: string | null; items: number; waitsFor: number | null; heldBy: 'freeze' | 'day' | null; late: boolean;
}
export const FREEZE_REASONS = ['รันค่าเสื่อม', 'ยกยอด', 'ปิดปี', 'user ที่ใช้เชื่อมมีปัญหา'] as const;
/** active: nothing is sent now. closes: the year that ends with this freeze, only for the reason ปิดปี. */
export interface Freeze {
  freezeId: number; companyCode: string; reason: string; startsAt: string; releasedAt: string | null; releasedBy: string | null;
  active: boolean; closes: number | null;
}
export interface OutboxPage {
  rows: OutboxLine[]; total: number; pageSize: number; counts: Partial<Record<OutboxStatus, number>>;
  lastRound: string | null; nextRound: string; standsStill: boolean;      // standsStill: the sender missed its last round
  freezes: Freeze[];
}
/** The page of one message. origin: what made it. openFrom: the first day of the open year. */
export interface OutboxMessage extends OutboxLine {
  origin: { requestNo: string | null; conflictId: number | null; roundNo: string | null; by: string | null };
  openFrom: string; today: string; mayAct: boolean;
}
/** What SAP has now in the fields of a message. live = false: SAP did not answer, these are the values of the last reading. */
export interface InSap { live: boolean; readAt: string | null; values: Record<string, string | null> }

export type ConflictAbout = 'ที่ตั้ง' | 'ผู้ถือครอง' | 'เลขป้าย' | 'Serial number';
/** What somebody saw at the thing: at which of the two places it stands and its label, or the number that is on it. */
export interface Seen { place?: 'AMS' | 'SAP'; tag?: string; serialNo?: string }
/** One question about one item. Location and room are one question, although they are two fields. */
export interface ConflictCase {
  conflictId: number; about: ConflictAbout; itemId: string; itemName: string; tagNo: string | null; asset: AssetKey | null;
  ams: string | null; amsSince: string | null; requestNo: string | null;
  sap: string | null; sapBefore: string | null; readAt: string | null;       // sapBefore: only when somebody changed it in SAP
  foundAt: string; status: Conflict['status']; decision: string | null; decidedBy: string | null;
  seen: { value: string | null; by: string; at: string } | null; fits: 'AMS' | 'SAP' | null; photos: number[];
  sending: OutboxStatus | null; equal: boolean;                              // sending: the message the decision made
  who: string; mine: boolean;                                                // who looks and decides, and is it the one who asks
}
export const SEEN_PHOTO = 'รูปจากการไปดูของ';
