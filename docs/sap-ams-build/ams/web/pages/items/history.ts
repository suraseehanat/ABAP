// The sentences of the history. The server sends what happened, this file says it in words.
import type { HistoryLine } from '../../../shared/types.ts';
import { FIELD as COPY_FIELD, shown, thai } from '../sync/words.ts';

export const FIELD: Record<string, string> = {
  ...COPY_FIELD, description: 'ชื่อ', name: 'ชื่อ', category: 'ประเภท', warranty_end: 'วันหมดประกัน', status: 'สถานะ',
};
const value = (v: string | null, l: HistoryLine) => v ? shown(v, l.source === 'SAP' ? l.field : null) : 'ว่าง';
const change = (l: HistoryLine) => `จาก ${value(l.from, l)} เป็น ${value(l.to, l)}`;
const baht = (l: HistoryLine) => `${new Intl.NumberFormat('en-US', { minimumFractionDigits: 2 }).format(Number(l.amount))} บาท`;

const SAY: Record<string, (l: HistoryLine) => string> = {
  'รับชิ้นส่วน': l => `รับ${l.note}มาติดตั้ง`,
  'ใช้เลข SAP': l => `ใช้เลข SAP ${l.to} (${l.note})`,
  'ที่ตั้งแรก': l => `ที่ตั้งแรกคือ ${l.to}`,
  'ย้าย': l => `ย้ายจาก ${l.from} ไป ${l.to}`,
  'ส่งมอบ': l => l.from ? `ส่งมอบจาก ${l.from} ให้ ${l.to ?? 'ส่วนกลางของพื้นที่'}` : `ผู้ถือครองคือ ${l.to}`,
  'พิมพ์ป้าย': l => `พิมพ์ป้าย ${l.to} ${l.field === '1' ? 'ใบแรก' : `ใบที่ ${l.field} เพราะใบเดิม${l.note}`}`,
  'ตรวจนับ': l => `ตรวจนับ ผล${l.to}${l.to === 'ผิดที่' ? ` เจอที่ ${l.note}` : ''}`,
  'แก้ข้อมูล': l => `แก้ข้อมูล ${FIELD[l.field!]} ${change(l)}`,
  'ราคาทุนเปลี่ยน': l => l.amount ? `ราคาทุนเปลี่ยนเป็น ${baht(l)}` : 'ราคาทุนเปลี่ยน',
};
export function sentence(l: HistoryLine): string {
  if (SAY[l.kind]) return SAY[l.kind](l);
  if (l.kind.startsWith('ขอ')) return `${l.kind} เหตุผล ${l.note} สถานะ ${l.to}`;
  if (l.source === 'AMS') return l.kind;
  if (l.field && l.field in FIELD && l.kind.endsWith('เปลี่ยน'))      // without the right to see amounts: only which field
    return `${thai(FIELD[l.field], 'ใน SAP เปลี่ยน')}${l.from || l.to ? change(l) : ''}`;
  return l.amount ? `${l.kind} ราคาทุน ${baht(l)}` : l.kind;
}
