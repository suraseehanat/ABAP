// The words of the queue: what a message is about, what SAP has answered, and who does the next step.
import { codeOf, meaningOf } from '../../../shared/sap-messages.ts';
import type { OutboxLine } from '../../../shared/types.ts';
import { day, place, short } from '../../ui.tsx';

/** The fields by their names in SAP: whoever repairs something looks for them in AS02. */
export const SAP_FIELD: Record<string, string> = {
  location: 'Location', room: 'Room', holder_no: 'Personnel number', tag_no: 'Inventory number', serial_no: 'Serial number',
  counted_on: 'Last inventory on', count_note: 'Inventory note',
};
export const shown = (field: string, value: string | null | undefined) =>
  !value ? 'ว่าง' : field === 'counted_on' ? day(value) : field === 'holder_no' ? short(value) : value;

/** ที่ตั้ง WELD / W-02 · ผู้ถือครอง 10000074 */
export function subject({ payload: p }: Pick<OutboxLine, 'payload'>): string {
  const parts = {
    counted_on: 'วันที่ตรวจนับล่าสุด', location: `ที่ตั้ง ${place(p)}`,
    holder_no: `ผู้ถือครอง ${shown('holder_no', p.holder_no)}`,
    tag_no: `เลขป้าย ${shown('tag_no', p.tag_no)}`, serial_no: `serial number ${shown('serial_no', p.serial_no)}`,
  };
  return Object.entries(parts).filter(([field]) => field in p).map(([, text]) => text).join(' · ');
}

const HELD = { freeze: 'งดส่งอยู่ จะส่งเองหลังปลด', day: 'ยังไม่ถึงวันที่มีผล' };
/** The last answer: its number, what it means, who does something now. */
export function answer(m: OutboxLine): { code: string; text: string; who: string } {
  if (m.status === 'ส่งแล้ว') return { code: '', text: 'SAP บันทึกแล้ว', who: '-' };
  if (m.status === 'ยกเลิก') return { code: '', text: m.lastError ?? '', who: '-' };
  const waits = m.status === 'รอส่ง', itself = 'ระบบส่งเอง';
  if (m.waitsFor) return { code: '', text: `รอรายการ ${m.waitsFor} ของเลขเดียวกันก่อน`, who: itself };
  if (waits && !m.tries)                              // also after ส่งซ้ำ
    return { code: '', text: m.heldBy ? HELD[m.heldBy] : 'ยังไม่ได้ส่ง', who: itself };
  const meaning = meaningOf(codeOf(m.sapMsg, m.lastError));
  return { code: m.sapMsg ?? '', text: meaning.what, who: waits && meaning.then !== 'stop' ? itself : meaning.who };
}

/** The words of SAP or of the network, to hand on to the experts. What AMS found out by itself has no more to say. */
export function fullText(m: OutboxLine): string | undefined {
  if (!m.lastError || m.status === 'ยกเลิก') return undefined;
  return m.sapMsg ? `${m.sapMsg} ${m.lastError}` : m.lastError.split(': ').slice(1).join(': ') || undefined;
}
