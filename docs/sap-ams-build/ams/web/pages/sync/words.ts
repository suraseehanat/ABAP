// Words for what the server tells about SAP: fields, values, asset classes, and what to do about a run that failed.
import type { SapEventRow, SyncRunRow } from '../../../shared/types.ts';

/** The classes of the sample company. Another company writes its own names here. */
export const CLASS: Record<string, string> = {
  '00001100': 'อาคาร', '00002000': 'เครื่องจักร', '00003100': 'ยานพาหนะ', '00003200': 'คอมพิวเตอร์',
  '00004000': 'งานระหว่างก่อสร้าง', '00005000': 'มูลค่าต่ำ',
};
export const className = (c: string) => `${c.replace(/^0+/, '')} ${CLASS[c] ?? ''}`.trim();
export const periodName = (p: { year: number; period: number }) => `${String(p.period).padStart(2, '0')}/${p.year}`;

/** ที่ตั้ง + ของเครื่องเชื่อม: Thai words follow each other without a space, after Latin letters and numbers there is one. */
export const thai = (word: string, next: string) => word + (/[ก-๙]$/.test(word) ? '' : ' ') + next;

// ---------- events
export const FIELD: Record<string, string> = {
  asset_class: 'asset class', description: 'ชื่อใน SAP', cost_center: 'cost center',
  plant: 'plant', location: 'ที่ตั้ง', room: 'ห้อง',
  holder_no: 'ผู้ถือครอง', tag_no: 'เลขป้าย', serial_no: 'serial number', quantity: 'จำนวน',
  first_acq_date: 'วันที่รับมูลค่าครั้งแรก', deactivation_date: 'วันที่ตัดออก',
  completeness: 'ความครบของทะเบียน', dep_key: 'วิธีคิดค่าเสื่อม', life_years: 'อายุใช้งาน (ปี)',
  life_periods: 'อายุใช้งาน (งวด)', dep_start: 'วันเริ่มคิดค่าเสื่อม', apc: 'ราคาทุน', nbv: 'แผนมูลค่าสิ้นปี',
};
/** Dates and numbers as people write them. Zeros in front are cut for the eye only. */
export function shown(v: string | null, field: string | null): string {
  if (!v) return '-';
  if (/^\d{4}-\d\d-\d\d$/.test(v)) return v.split('-').reverse().join('.');
  if (field === 'apc' || field === 'nbv') return new Intl.NumberFormat('en-US', { minimumFractionDigits: 2 }).format(Number(v));
  if (field === 'quantity') return String(Number(v));
  return field === 'cost_center' ? v.replace(/^0+/, '') : v;
}
/** 000000200015-0000 -> 200015-0 */
export const shortAsset = (v: string) => v.split('-').map(part => part.replace(/^0+(?=.)/, '')).join('-');

/** What somebody has to do about an event, empty when AMS has done all there is to do. */
export function nextStep(e: SapEventRow): string {
  if (e.kind === 'ทะเบียนใหม่') return e.items || e.gone ? '' : 'ยังไม่มีของใน AMS ที่ใช้เลขนี้';
  if (e.kind === 'ตัดออก') return e.items ? 'ใน AMS ยังมีของที่ใช้เลขนี้' : '';
  if (e.kind === 'กลับรายการตัดออก') return 'ดูว่าสถานะของใน AMS ต้องกลับด้วยหรือไม่';
  if (e.kind === 'จำนวนเปลี่ยน') return e.items && e.items !== Number(e.to) ? `ใน AMS มี ${e.items} ชิ้น` : '';
  if (e.kind === 'กลับรายการซื้อ') return 'ถามบัญชีสินทรัพย์ ของยังอยู่ใน AMS';
  if (e.kind === 'หาไม่เจอใน SAP') return 'ให้ทีม SAP ดูว่าถูกลบ หรือ AMS ไม่มีสิทธิ์อ่าน';
  return '';
}

// ---------- runs
export function whatWasRead(r: SyncRunRow): string {
  if (r.mode === 'single') return `ทะเบียน ${r.about}`;
  if (r.mode === 'posted') return `ยอดที่ลงแล้ว งวด ${r.about}`;
  return r.mode === 'codes' ? 'รหัสที่ตั้งและ cost center' : 'ทะเบียนทั้งบริษัท';
}
/** The other pages say "tell the administrator". Here he is, so each reason comes with what to do and whom to call. */
const REPAIR: Record<string, string> = {
  sap_unreachable: 'SAP ไม่ตอบ ดูว่า SAP เปิดอยู่และเครือข่ายถึงกัน แล้วอ่านใหม่',
  sap_login: 'SAP ไม่รับ user ของ AMS ระบบหยุดถามแล้วเพื่อไม่ให้ user ถูกล็อก'
    + ' ให้ทีม SAP ตรวจ AMSRFC01 แก้รหัสผ่านหรือใบรับรอง แล้วเริ่ม AMS ใหม่',
  sap_no_permission: 'AMSRFC01 ขาดสิทธิ์อ่านบางกลุ่ม ส่งข้อความด้านล่างให้ทีม SAP แล้วอ่านใหม่',
  sap_service: 'บริการของ AMS ใน SAP ไม่พร้อม ส่งข้อความด้านล่างให้ทีม ABAP แล้วอ่านใหม่',
  sap_not_found: 'SAP ไม่มีทะเบียนที่ถาม ดูเลขสินทรัพย์หรือ company code กับบัญชีสินทรัพย์',
  sap_no_location: 'มีทะเบียนที่ไม่มีช่วงที่ตั้งของวันนี้ ให้บัญชีสินทรัพย์เปิดดูใน AS03',
  sap_no_plan: 'SAP ยังไม่มีแผนค่าเสื่อมของปีนี้ ให้บัญชีสินทรัพย์ยกยอดเข้าปีใหม่ด้วย FAGLGVTR แล้วอ่านใหม่',
  sync_gone: 'ทะเบียนหายพร้อมกันหลายใบ จึงยังไม่ทับข้อมูลเดิม ให้ทีม SAP ดูว่า AMSRFC01 ขาดสิทธิ์ หรือทะเบียนถูกลบจริง',
  sync_codes_gone: 'รหัสหายพร้อมกันหลายตัว จึงยังไม่ทับข้อมูลเดิม'
    + ' ให้ทีม SAP ดูว่าส่งมาไม่ครบ หรือรหัสถูกลบจริง',
  sync_incomplete: 'SAP ส่งมาไม่ครบ จึงยังไม่ทับข้อมูลเดิม ส่งข้อความด้านล่างให้ทีม ABAP',
  sync_crashed: 'โปรแกรมหยุดกลางรอบ ข้อมูลเดิมยังอยู่ อ่านใหม่ได้',
  period_not_confirmed: 'บัญชียังไม่ได้ยืนยันงวดนี้',
  period_negative: 'SAP ส่งราคาทุนหรือมูลค่าสุทธิติดลบมา'
    + ' ให้บัญชีดูใน AW01N ว่ายกยอดเข้าปีแล้วหรือยัง แล้วอ่านใหม่',
  period_empty: 'SAP ยังไม่มียอดของงวดนี้ ถามบัญชีว่ารันค่าเสื่อมแล้วหรือยัง',
};
/** "sap_unreachable: ECONNREFUSED ..." -> what to do, and the part for the experts */
export function failure(error: string): { code: string; repair: string; detail: string } {
  const [, code, detail = ''] = /^(\w+)(?:: (.*))?$/s.exec(error) ?? [];
  return { code: code ?? '', repair: REPAIR[code ?? ''] ?? 'AMS มีปัญหาเอง ส่งข้อความด้านล่างให้ทีมที่ดูแลโปรแกรม', detail };
}
