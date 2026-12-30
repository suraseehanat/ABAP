// The path of a request in words: what is done, who has to act now, and what comes next.
import type { RequestStep } from '../shared/types.ts';
import { mayDecide, mayReceive, type Known } from './request-rules.ts';
import type { Dossier } from './request-view.ts';

export const nameOf = (d: Dossier, id: string) => d.people.find(p => p.userId === id)?.name ?? id;

export function stepsOf(d: Dossier): RequestStep[] {
  const { q } = d;
  const done = (title: string, by: string, at: string): RequestStep => ({ title, who: nameOf(d, by), at, state: 'done' });
  const path = [done('ขอ', q.requested_by, q.requested_on)];
  if (q.approved_by) path.push(done('อนุมัติ', q.approved_by, q.approved_on));
  if (q.confirmed_by) path.push(done('รับของ', q.confirmed_by, q.confirmed_at));
  if (q.posted_by) path.push(done('ลงบัญชี', q.posted_by, q.posted_on));
  if (q.closed_by) path.push({ ...done(q.status, q.closed_by, q.closed_at), state: 'stopped', note: q.closed_reason });
  if (q.status === 'เสร็จ') path.push(...sapStep(d));
  const [now, ...next] = toDo(d);
  return [...path, ...(now ? [{ ...now, state: 'now' as const }] : []), ...next];
}

/** What is still to do. The names come from the same rules that let these people press the button. */
function toDo(d: Dossier): RequestStep[] {
  const { q } = d, step = (title: string, note: string): RequestStep => ({ title, note, who: null, at: null, state: 'next' });
  const names = (may: (p: Known) => boolean) => d.people.filter(p => p.active && may(p)).map(p => p.name).join(' หรือ ');
  if (q.closed_by || q.status === 'เสร็จ') return [];
  const steps: RequestStep[] = [];
  if (!q.approved_by) steps.push(step('อนุมัติ', `รออนุมัติจาก${names(p => mayDecide(p, q.requested_by, d.items)) || 'หัวหน้าแผนก'}`));
  if (q.found_again) return [step('ยกเลิก', `มีคนเห็นของแล้ว รอ${nameOf(d, q.requested_by)}ยกเลิกคำขอนี้`)];
  if (q.type === 'ตัดออก') return [...steps, step('ลงบัญชี', 'รอเลขเอกสาร SAP จากบัญชีสินทรัพย์')];
  if (!q.confirmed_by) steps.push(step('รับของ', `รอยืนยันรับจาก${names(p => mayReceive(p, q)) || 'ปลายทาง'}`));
  if (q.type === 'เปลี่ยน cost center') steps.push(step('ลงบัญชี', 'รอบัญชีสินทรัพย์แก้ cost center ใน SAP'));
  return steps;
}

/** What became of the message for SAP. The request is finished either way, because the item has really moved.
 *  There is no message when several items share one SAP number, then there is no step. */
function sapStep({ messages, moves }: Dossier): RequestStep[] {
  const step = (state: RequestStep['state'], note: string | null, at: string | null = null): RequestStep[] =>
    [{ title: 'ส่งเข้า SAP', who: null, at, state, note }];
  if (moves.some(m => m.late)) return step('stopped', 'ย้ายก่อนครั้งที่บันทึกไปแล้ว AMS จึงไม่ส่ง บัญชีสินทรัพย์แทรกช่วงนี้ใน AS02 เอง');
  if (messages.some(m => m.status === 'SAP ไม่รับ')) return step('stopped', 'SAP ไม่รับ ผู้ดูแลระบบ AMS กำลังแก้');
  if (messages.some(m => m.status === 'รอส่ง')) return step('next', 'ระบบส่งให้เองในรอบถัดไป');
  const sent = messages.find(m => m.status === 'ส่งแล้ว');
  return sent ? step('done', null, sent.sent_at) : [];
}
