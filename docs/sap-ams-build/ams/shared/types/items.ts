// One item, the list, and what stands on the page of an item.
import type { AssetKey, Place } from './basics.ts';
import type { RequestStatus, RequestType } from './requests.ts';
import type { OutboxStatus } from './sender.ts';

export type ItemStatus = 'ยังไม่ส่งมอบ' | 'พร้อมใช้' | 'ส่งซ่อม' | 'ให้ยืม' | 'หาไม่เจอ' | 'รอตัดออก' | 'ตัดออกแล้ว';
export interface Item extends Place {
  itemId: string; tagNo: string | null; name: string; status: ItemStatus;
  keeper: string;                                     // name of the area keeper
  parentItemId?: string | null; category?: string | null; serialNo?: string | null; holderNo?: string | null;
  receivedOn?: string | null; readyOn?: string | null; warrantyEnd?: string | null;
  sap?: SapAsset | null;                              // null = no SAP number yet
  accountStatus?: string;                             // the accounting status AMS works out
}
/** The copy of the register, without its amounts. */
export interface SapAsset extends AssetKey, Place {
  assetClass: string; description: string; costCenter: string | null; holderNo: string | null;
  tagNo: string | null; serialNo: string | null; quantity: string | null;
  firstAcqDate: string | null; deactivationDate: string | null; completeness: number | null;
  readAt: string;
}
/** A SAP number an item uses or used. items = how many items share it today. */
export interface SapNumber extends AssetKey { validFrom: string; validTo: string | null; items: number }

export interface ItemList {
  items: (Item & { number: SapNumber | null })[]; total: number; pageSize: number; value?: ValueTotal | null;
}
/** One item as its page shows it. For people who may only see the name, everything after may is missing. */
export interface ItemPage extends Item {
  photo: number | null;                               // newest photo of the whole machine
  may: {
    see: boolean; money: boolean; correct: boolean; attach: boolean; move: boolean; handOver: boolean; writeOff: boolean;
  };
  number?: SapNumber | null;                          // the newest one, also after it was closed
  openRequest?: { requestNo: string; type: RequestType; status: RequestStatus | 'รอรับของ' } | null;
  related?: { itemId: string; name: string; tagNo: string | null }[];
  costCenterName?: string | null;
  sending?: OutboxStatus | null;                      // the oldest message to SAP that is still open
}

type ValueType = 'posted' | 'plan';
export interface SapValue {
  area: string; valueType: ValueType; valueDate: string; readAt: string;
  apc: string; nbv: string; periodDep: string | null;
}
export interface ItemValues { number: SapNumber | null; values: SapValue[] }
/** One sum over SAP numbers, with everything a reader needs to find it again in SAP. */
export interface ValueTotal {
  companyCode: string; area: string; valueType: ValueType; valueDate: string; readAt: string; numbers: number; nbv: string;
}

/** Kinds of files in ams_file. WHOLE_PHOTO is the one that stands beside the name of an item. */
export const WHOLE_PHOTO = 'รูปทั้งเครื่อง';
/** A paper with an amount on it: open only to people who may see amounts. */
export const INVOICE = 'ใบกำกับภาษี';
export const ITEM_PAPERS = ['ใบรับมอบ', INVOICE, 'เล่มทะเบียนรถ', 'ใบรับซาก'];
export interface ItemFile {
  fileId: number; kind: string; mime: string; takenOn: string | null; docNo: string | null; docDate: string | null;
  addedBy: string; addedAt: string;
}
/** One line of the history. The screen turns it into a sentence (web/pages/items/history.ts). */
export interface HistoryLine {
  kind: string; on: string; at: string | null; field: string | null; from: string | null; to: string | null;
  ref: string | null; note: string | null; amount?: string | null; by: string | null; source: 'AMS' | 'SAP';
}

/** GET /api/places: only codes that may be chosen today. */
export interface Places {
  plants: { plant: string; name: string }[];
  locations: { plant: string; location: string; name: string; rooms: string[] }[];
  categories: string[];
}
/** One card of the first page. count: null = one last button to press, there is nothing to count. */
export interface Todo { title: string; count: number | null; path: string; urgent: boolean }
