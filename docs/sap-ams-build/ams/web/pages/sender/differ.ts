// Words about a difference between AMS and SAP, the same in the list and on the page of one.
import type { ConflictAbout, ConflictCase } from '../../../shared/types.ts';
import { short } from '../../ui.tsx';

/** question: what somebody in front of the thing has to find out. correct: the button when SAP is right. */
export const WORDS: Record<ConflictAbout, { question: string; correct: string }> = {
  'ที่ตั้ง': { question: 'ของตั้งอยู่ที่ไหน', correct: 'SAP ถูก แก้ที่ตั้งใน AMS' },
  'ผู้ถือครอง': { question: 'ใครถือของชิ้นนี้อยู่', correct: 'SAP ถูก แก้ผู้ถือครองใน AMS' },
  'เลขป้าย': { question: 'ป้ายที่ติดอยู่เป็นเลขอะไร', correct: 'SAP ถูก แก้เลขป้ายใน AMS' },
  'Serial number': { question: 'แผ่นป้ายของผู้ผลิตเขียนเลขอะไร', correct: 'SAP ถูก แก้ serial number ใน AMS' },
};
export const valueText = (c: ConflictCase, value: string | null) =>
  !value ? 'ว่าง' : c.about === 'ผู้ถือครอง' ? short(value) : value;

/** After a decision the row waits for a morning that finds both sides equal. People should read that, not รอตัดสิน. */
export const stateOf = (c: ConflictCase) => c.status !== 'ปิดแล้ว' && c.decision ? 'ตัดสินแล้ว'
  : c.status === 'ปิดแล้ว' ? c.decision ?? 'ค่าตรงกันเอง' : c.status;
export const toneOf = (c: ConflictCase) => c.status === 'ปิดแล้ว' ? 'Positive' : c.decision ? 'Information' : 'Critical';

/** What happens now, in one sentence. */
export function nextOf(c: ConflictCase): string {
  const result = `${c.decidedBy} ตัดสินว่า ${c.decision}`, closes = 'รอบอ่านเช้าจะปิดเรื่องให้';
  if (c.status === 'ปิดแล้ว') return c.decision ? result : 'ค่ากลับมาตรงกันเอง จึงปิดโดยไม่มีผลตัดสิน';
  if (c.decision && c.equal) return `${result} สองระบบตรงกันแล้ว ${closes}`;
  if (c.sending === 'SAP ไม่รับ') return `${result} แต่ SAP ไม่รับ ผู้ดูแลระบบ AMS ต้องแก้ก่อน`;
  if (c.decision) return `${result} ระบบจะส่งเข้า SAP ในรอบถัดไป`;
  if (c.equal) return `สองระบบกลับมาตรงกันแล้ว ${closes}`;
  if (c.mine) return '';
  return c.status === 'รอดูของ' ? `รอ${c.who} ไปดูของ` : `รอ${c.who} ตัดสิน`;
}
