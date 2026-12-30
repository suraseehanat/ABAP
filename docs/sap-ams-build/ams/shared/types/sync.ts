// What was read from SAP: the runs, the events, the posted values, the codes.
import type { AssetKey, Role } from './basics.ts';

/** about: which asset or period, empty when the run read the whole company. */
export interface SyncRunRow {
  runId: number; mode: string; about: string | null; startedAt: string; finishedAt: string | null;
  readCount: number | null; changedCount: number | null; error: string | null;
  running: boolean;                                   // open, and not for so long that it has crashed
  /** What stopped the run, because too many were gone at once: 200006-0, or cost center 1030
   *  (1000). Whoever confirms that they are really gone sends exactly these names back. */
  missing: string[] | null;
}
/** Something that waits too long, and the role that has to do it. */
export interface Overdue { title: string; who: Role; path: string; count: number; since: string | null }
export interface SyncPage { runs: SyncRunRow[]; lastGood: string | null; stale: boolean; overdue: Overdue[] }

export const EVENT_KINDS = [
  'ทะเบียนใหม่', 'มีมูลค่า', 'ราคาทุนเปลี่ยน', 'กลับรายการซื้อ', 'จำนวนเปลี่ยน', 'ตัดออก', 'กลับรายการตัดออก',
  'cost center เปลี่ยน', 'ที่ตั้งเปลี่ยน', 'ผู้ถือครองเปลี่ยน', 'หาไม่เจอใน SAP', 'ข้อมูลอื่นเปลี่ยน',
] as const;
export type EventKind = typeof EVENT_KINDS[number];
/** One thing that was different from the reading before. eventDate
 *  is the day SAP gives, foundAt the run that saw it. */
export interface SapEventRow extends AssetKey {
  eventId: number; foundAt: string; description: string; kind: EventKind;
  field: string | null; from: string | null; to: string | null; eventDate: string | null;
  amount?: string | null;                             // missing for people who may not see amounts
  // how many items use the number today, and which one when it is only one
  items: number; itemId: string | null;
  gone: boolean;                                      // retired in SAP since then
}
export interface SapEventList { events: SapEventRow[]; total: number; pageSize: number }

export type PeriodStatus = 'รออ่าน' | 'ยอดไม่ตรง' | 'รอเผยแพร่' | 'เผยแพร่แล้ว';
export interface PeriodKey { company: string; year: number; period: number }
export interface PeriodView extends PeriodKey {
  area: string; valueDate: string; status: PeriodStatus; confirmedBy: string; confirmedAt: string;
  readAt: string | null; publishedAt: string | null; lines: PeriodLine[];
  withoutCosts: string[];                             // 200012-0 has a book value and no costs
  run: SyncRunRow | null;                             // the newest reading of the period
}
/** Depreciation of one asset class in one period: what SAP
 *  has posted beside what accounting has confirmed. */
export interface PeriodLine { assetClass: string; assets: number; read: string; confirmed: string; difference: string }
/** next: the period that comes after the last confirmed one, and the day from which it can be confirmed. */
export interface PeriodPage {
  periods: PeriodView[]; next: PeriodKey & { from: string; open: boolean }; classes: string[];
}

export type CodeStatus = 'ใหม่ รอเปิดใช้' | 'ใช้อยู่' | 'ปิดไม่ให้เลือก';
export interface PlantCode { plant: string; name: string; status: CodeStatus }
export interface LocationCode { plant: string; location: string; name: string; status: CodeStatus; items: number }
export interface CostCenterCode { controllingArea: string; costCenter: string; name: string; status: CodeStatus }
export interface CodePage {
  lastRun: SyncRunRow | null; plants: PlantCode[]; locations: LocationCode[]; costCenters: CostCenterCode[];
  renamed: Renamed[];                                 // by the newest run
}
/** plant: only for a location. validFrom: only for a cost
 *  center, the day from which it has the new name. */
export interface Renamed {
  what: 'โรงงาน' | 'ที่ตั้ง' | 'cost center'; code: string; plant: string | null;
  validFrom: string | null; from: string; to: string;
}
export interface Room { plant: string; location: string; room: string; items: number }
