// The two ways to end a message that SAP has not taken: cancel it with a reason, or put one with another day in its place.
import { DatePicker, Label, TextArea } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { OutboxMessage } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Ask } from '../../Ask.tsx';
import { go } from '../../router.ts';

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
export function AnewDialog({ message: m, onClose }: Props) {
  const [on, setOn] = useState(m.effectiveOn < m.openFrom ? m.openFrom : m.effectiveOn);
  const save = async () => {
    const { messageId } = await api.post<{ messageId: number }>(`/outbox/${m.messageId}/retry`, { effectiveOn: on });
    go(`/sap/outbox/${messageId}`, true);
  };
  return (
    <Ask title="ส่งใหม่ด้วยวันที่อื่น" ok="สร้างรายการใหม่" onOk={save} onClose={onClose}>
      <p>ใส่วันที่ที่บัญชีเลือก วันที่ย้ายจริงใน AMS ไม่เปลี่ยน และรายการเดิมจะเป็น ยกเลิก</p>
      <Label for="on">วันที่มีผลใน SAP</Label>
      <DatePicker id="on" value={on} minDate={m.openFrom} maxDate={m.today} valueFormat="yyyy-MM-dd"
        displayFormat="dd.MM.yyyy" primaryCalendarType="Gregorian" onChange={e => setOn(e.detail.value)} />
    </Ask>
  );
}
