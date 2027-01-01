// The keeper corrects what stands wrong on the page. Place and holder are not here: they change with a request.
import { Bar, Button, ComboBox, ComboBoxItem, DatePicker, Dialog, Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { ItemPage, Places } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useAction, useLoad } from '../../ui.tsx';

const FIELDS = ['name', 'category', 'serialNo', 'warrantyEnd'] as const;
type Values = Record<typeof FIELDS[number], string>;

/** onClose is called after saving and after giving up. Either way the page reads the item again. */
export function CorrectDialog({ item, onClose }: { item: ItemPage; onClose: () => void }) {
  const was = Object.fromEntries(FIELDS.map(f => [f, item[f] ?? ''])) as Values;
  const [now, setNow] = useState(was);
  const set = (field: keyof Values) => (e: { target: { value: string } }) => setNow(v => ({ ...v, [field]: e.target.value }));
  const categories = useLoad(() => api.get<Places>('/places')).data?.categories ?? [];
  const { busy, error, run } = useAction();
  const changed = FIELDS.filter(f => now[f].trim() !== was[f]);
  const save = () => run(async () => {
    // was goes along: the server refuses when a colleague has changed the same field in the meantime
    const body = Object.fromEntries(changed.map(f => [f, { was: was[f], now: now[f].trim() }]));
    await api.post(`/items/${item.itemId}`, body);
    onClose();
  });
  const ready = !busy && changed.length > 0 && now.name.trim();
  const buttons = (
    <>
      <Button onClick={onClose}>ยกเลิก</Button>
      <Button design="Emphasized" disabled={!ready} onClick={save}>{busy ? 'กำลังบันทึก' : 'บันทึก'}</Button>
    </>
  );
  return (
    <Dialog open headerText="แก้ข้อมูล" onClose={onClose} footer={<Bar design="Footer" endContent={buttons} />}>
      <div className="item-fields">
        {error && <Strip design="Negative">{error}</Strip>}
        <Label for="name" required>ชื่อ</Label>
        <Input id="name" value={now.name} maxlength={100} onInput={set('name')}
          valueState={now.name.trim() ? 'None' : 'Negative'} />
        <Label for="category">ประเภท</Label>
        <ComboBox id="category" value={now.category} filter="Contains" onInput={set('category')} onChange={set('category')}>
          {categories.map(c => <ComboBoxItem key={c} text={c} />)}
        </ComboBox>
        <Label for="serial">Serial number</Label>
        <Input id="serial" value={now.serialNo} maxlength={30} onInput={set('serialNo')}
          valueState={now.serialNo.trim().length > 18 ? 'Critical' : 'None'}
          valueStateMessage={<div>SAP เก็บได้ 18 ตัว เลขที่ยาวกว่านี้จะอยู่ใน AMS เท่านั้น</div>} />
        <Label for="warranty">หมดประกัน</Label>
        <DatePicker id="warranty" value={now.warrantyEnd} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
          primaryCalendarType="Gregorian" placeholder="31.12.2027"
          onChange={e => setNow(v => ({ ...v, warrantyEnd: e.detail.value }))} />
      </div>
    </Dialog>
  );
}
