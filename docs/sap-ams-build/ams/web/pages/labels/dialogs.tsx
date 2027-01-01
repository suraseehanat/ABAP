// The two small questions of the print page: numbers for what, and why is this number closed.
import { Input, Label, Option, Select, Text } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { TAG_GROUPS, type TagRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Ask } from '../../Ask.tsx';

/** "From ... to" only when all of them are ours. Somebody who reserves at the same moment may have got
 *  one in between. */
function numbers(tags: string[]) {
  const [first, last] = [tags[0], tags.at(-1)!].map(tag => Number(tag.slice(-4)));
  return last - first === tags.length - 1 ? `ตั้งแต่ ${tags[0]} ถึง ${tags.at(-1)}` : `คือ ${tags.join(', ')}`;
}

export function ReserveDialog({ onClose, onDone }: { onClose: () => void; onDone: (text: string) => void }) {
  const [group, setGroup] = useState('MC');
  const [count, setCount] = useState('1');
  const [reservedFor, setReservedFor] = useState('');
  const reserve = async () => {
    const { tags } = await api.post<{ tags: string[] }>('/labels/reserve', { group, count: Number(count), reservedFor });
    onDone(tags.length === 1 ? `จองเลข ${tags[0]} แล้ว`
      : `จองแล้ว ${tags.length} เลข ${numbers(tags)}`);
  };
  return (
    <Ask title="จองเลขใหม่" ok="จอง" ready={!!reservedFor.trim()} onOk={reserve} onClose={onClose}>
      <Label for="group">กลุ่ม เลือกจากของที่เห็น</Label>
      <Select id="group" value={group} onChange={e => setGroup(e.target.value!)}>
        {Object.entries(TAG_GROUPS).map(([key, name]) => <Option key={key} value={key}>{`${key} ${name}`}</Option>)}
      </Select>
      <Label for="count">จำนวน</Label>
      <Input id="count" type="Number" value={count} onInput={e => setCount(e.target.value)} />
      <Label for="for" required>จองให้ของอะไร</Label>
      <Input id="for" value={reservedFor} maxlength={60} placeholder="ชื่อของ หรือเลขใบขอซื้อ"
        onInput={e => setReservedFor(e.target.value)} />
    </Ask>
  );
}

export function CloseDialog({ label, onClose, onDone }: { label: TagRow; onClose: () => void; onDone: (text: string) => void }) {
  const [reason, setReason] = useState('');
  const close = async () => { await api.post(`/labels/${label.tagNo}/close`, { reason }); onDone(`ปิดเลข ${label.tagNo} แล้ว`); };
  return (
    <Ask title={`ปิดเลข ${label.tagNo}`} ok="ปิดเลข" ready={!!reason.trim()} onOk={close} onClose={onClose}>
      <Text>จองให้ {label.reservedFor} เลขที่ปิดแล้วเปิดใหม่ไม่ได้ และไม่ออกซ้ำให้ของชิ้นอื่น</Text>
      <Label for="why" required>เหตุผล</Label>
      <Input id="why" value={reason} maxlength={60} placeholder="เช่น ยกเลิกใบขอซื้อ" onInput={e => setReason(e.target.value)} />
    </Ask>
  );
}
