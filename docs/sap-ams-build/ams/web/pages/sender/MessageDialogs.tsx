// Two ways to end a message that SAP has not taken: cancel it, or put a new one in its place.
import { DatePicker, Label, TextArea } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { OutboxMessage } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Ask } from '../../Ask.tsx';
import { go } from '../../router.ts';
import { day } from '../../ui.tsx';

type Props = { message: OutboxMessage; onClose: () => void };
export function CancelDialog({ message: m, onClose, onDone }: Props & { onDone: () => void }) {
  const [reason, setReason] = useState('');
  const save = () => api.post(`/outbox/${m.messageId}/cancel`, { reason }).then(onDone);
  return (
    <Ask title={`ยกเลิกรายการ ${m.messageId}`} ok="ยกเลิกรายการ" ready={!!reason.trim()} onOk={save} onClose={onClose}>
      <p>{'counted_on' in m.payload ? 'SAP จะไม่ได้วันที่นับของรอบนี้'
        : 'SAP จะยังเป็นค่าเดิม ถ้าไม่มีใครแก้ รอบอ่านเช้าจะเปิดเรื่องให้คนไปดูของ'}</p>
      <Label for="why" required>เหตุผล</Label>
      <TextArea id="why" rows={3} maxlength={200} value={reason} onInput={e => setReason(e.target.value)} />
    </Ask>
  );
}
/** sameDay: only the number of the message was wrong, so there is no day to choose. */
export function AnewDialog({ message: m, sameDay, onClose }: Props & { sameDay: boolean }) {
  const [on, setOn] = useState(m.effectiveOn < m.openFrom ? m.openFrom : m.effectiveOn);
  const save = async () => {
    const how = sameDay ? { newNumber: true } : { effectiveOn: on };
    const path = `/outbox/${m.messageId}/retry`;
    const { messageId } = await api.post<{ messageId: number }>(path, how);
    go(`/sap/outbox/${messageId}`, true);
  };
  if (sameDay) return (
    <Ask title="ส่งใหม่ด้วยเลขใหม่" ok="สร้างรายการใหม่" onOk={save} onClose={onClose}>
      <p>
        รายการใหม่มีค่าเดิมและวันที่มีผลเดิม {day(m.effectiveOn)} เปลี่ยนแค่เลขรายการ
        และรายการเดิมจะเป็น ยกเลิก
      </p>
    </Ask>
  );
  return (
    <Ask title="ส่งใหม่ด้วยวันที่อื่น" ok="สร้างรายการใหม่" onOk={save} onClose={onClose}>
      <p>ใส่วันที่ที่บัญชีเลือก วันที่ย้ายจริงใน AMS ไม่เปลี่ยน และรายการเดิมจะเป็น ยกเลิก</p>
      <Label for="on">วันที่มีผลใน SAP</Label>
      <DatePicker id="on" value={on} minDate={m.openFrom} maxDate={m.today} valueFormat="yyyy-MM-dd"
        displayFormat="dd.MM.yyyy" primaryCalendarType="Gregorian" onChange={e => setOn(e.detail.value)} />
    </Ask>
  );
}
