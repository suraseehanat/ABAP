// The two small questions of the print page: numbers for what, and why is this number closed.
import { Bar, Button, Dialog, Input, Label, Option, Select, Text } from '@ui5/webcomponents-react';
import { useState, type ReactNode } from 'react';
import { TAG_GROUPS, type TagRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useAction } from '../../ui.tsx';

interface QuestionProps {
  title: string; ok: string; ready: boolean; children: ReactNode;
  ask: () => Promise<void>; onClose: () => void;
}

function Question({ title, ok, ready, ask, onClose, children }: QuestionProps) {
  const { busy, error, run } = useAction();
  return (
    <Dialog open headerText={title} onClose={onClose} footer={<Bar design="Footer" endContent={<>
      <Button design="Emphasized" disabled={!ready || busy} onClick={() => run(ask)}>{ok}</Button>
      <Button design="Transparent" onClick={onClose}>ยกเลิก</Button>
    </>} />}>
      <div className="tag-question">
        {error && <Strip design="Negative">{error}</Strip>}
        {children}
      </div>
    </Dialog>
  );
}

export function ReserveDialog({ onClose, onDone }: { onClose: () => void; onDone: (text: string) => void }) {
  const [group, setGroup] = useState('MC');
  const [count, setCount] = useState('1');
  const [reservedFor, setReservedFor] = useState('');
  const ask = async () => {
    const { tags } = await api.post<{ tags: string[] }>('/labels/reserve', { group, count: Number(count), reservedFor });
    onDone(tags.length === 1 ? `จองเลข ${tags[0]} แล้ว` : `จองแล้ว ${tags.length} เลข ตั้งแต่ ${tags[0]} ถึง ${tags.at(-1)}`);
  };
  return (
    <Question title="จองเลขใหม่" ok="จอง" ready={!!reservedFor.trim()} ask={ask} onClose={onClose}>
      <Label for="group">กลุ่ม เลือกจากของที่เห็น</Label>
      <Select id="group" value={group} onChange={e => setGroup(e.target.value!)}>
        {Object.entries(TAG_GROUPS).map(([key, name]) => <Option key={key} value={key}>{`${key} ${name}`}</Option>)}
      </Select>
      <Label for="count">จำนวน</Label>
      <Input id="count" type="Number" value={count} onInput={e => setCount(e.target.value)} />
      <Label for="for" required>จองให้ของอะไร</Label>
      <Input id="for" value={reservedFor} maxlength={60} placeholder="ชื่อของ หรือเลขใบขอซื้อ"
        onInput={e => setReservedFor(e.target.value)} />
    </Question>
  );
}

export function CloseDialog({ label, onClose, onDone }: { label: TagRow; onClose: () => void; onDone: (text: string) => void }) {
  const [reason, setReason] = useState('');
  const ask = async () => { await api.post(`/labels/${label.tagNo}/close`, { reason }); onDone(`ปิดเลข ${label.tagNo} แล้ว`); };
  return (
    <Question title={`ปิดเลข ${label.tagNo}`} ok="ปิดเลข" ready={!!reason.trim()} ask={ask} onClose={onClose}>
      <Text>จองให้ {label.reservedFor} เลขที่ปิดแล้วเปิดใหม่ไม่ได้ และไม่ออกซ้ำให้ของชิ้นอื่น</Text>
      <Label for="why" required>เหตุผล</Label>
      <Input id="why" value={reason} maxlength={60} placeholder="เช่น ยกเลิกใบขอซื้อ" onInput={e => setReason(e.target.value)} />
    </Question>
  );
}
