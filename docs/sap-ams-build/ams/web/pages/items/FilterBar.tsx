// The filter of the list. It keeps nothing itself: every choice goes into the address and comes back from there.
import '@ui5/webcomponents-icons/dist/filter.js';
import { Button, Input, Label, Option, Select } from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import type { Places } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { useLoad } from '../../ui.tsx';

export type Filter = Record<string, string>;
export const EVERY = 'ทุกสถานะ';
const STATUS = ['ยังไม่ตัดออก', EVERY, 'ยังไม่ส่งมอบ', 'พร้อมใช้', 'ส่งซ่อม', 'ให้ยืม', 'หาไม่เจอ', 'รอตัดออก', 'ตัดออกแล้ว'];
const NONE: Places = { plants: [], locations: [], categories: [] };

interface ChoiceProps { label: string; value: string; options: [string, string][]; onChoose: (value: string) => void }
function Choice({ label, value, options, onChoose }: ChoiceProps) {
  return (
    <div>
      <Label>{label}</Label>
      <Select accessibleName={label} onChange={e => onChoose((e.detail.selectedOption as HTMLElement).dataset.value!)}>
        {options.map(([v, text]) => <Option key={v} data-value={v} selected={v === value}>{text}</Option>)}
      </Select>
    </div>
  );
}

export function FilterBar({ filter, onChange }: { filter: Filter; onChange: (change: Filter) => void }) {
  const places = useLoad(() => api.get<Places>('/places')).data ?? NONE;
  const [text, setText] = useState({ q: '', holder: '' });
  const [open, setOpen] = useState(false);               // only the phone hides the choices
  useEffect(() => setText({ q: filter.q ?? '', holder: filter.holder ?? '' }), [filter.q, filter.holder]);

  const all: [string, string] = ['', 'ทั้งหมด'];
  const same = (code: string): [string, string] => [code, code];
  const rooms = places.locations.find(l => l.location === filter.location)?.rooms ?? [];
  const noRoom: [string, string] = ['', filter.location ? 'ไม่มีห้อง' : 'เลือกที่ตั้งก่อน'];
  const chosen = ['location', 'room', 'category', 'holder'].filter(k => filter[k]).length;
  return (
    <form className="card list-filter" onSubmit={e => { e.preventDefault(); onChange(text); }}>
      <div className="search">
        <Input type="Search" accessibleName="ค้นหา" placeholder="ชื่อ เลขป้าย serial หรือเลข SAP" showClearIcon
          value={text.q} onInput={e => setText({ ...text, q: e.target.value })} onChange={() => onChange(text)} />
        <Button type="Submit" design="Emphasized" icon="search" tooltip="ค้นหา" />
        <Button className="more" icon="filter" tooltip="ตัวกรอง" onClick={() => setOpen(!open)}>{chosen || ''}</Button>
      </div>
      <div className={open ? 'choices open' : 'choices'}>
        <Choice label="ที่ตั้ง" value={filter.location ?? ''} onChoose={location => onChange({ location, room: '' })}
          options={[all, ...places.locations.map(l => same(l.location))]} />
        <Choice label="ห้อง" value={filter.room ?? ''} onChoose={room => onChange({ room })}
          options={rooms.length ? [all, ...rooms.map(same)] : [noRoom]} />
        <Choice label="ประเภท" value={filter.category ?? ''} onChoose={category => onChange({ category })}
          options={[all, ...places.categories.map(same)]} />
        <Choice label="สถานะของชิ้น" value={filter.status} onChoose={status => onChange({ status })} options={STATUS.map(same)} />
        <div>
          <Label>ผู้ถือครอง</Label>
          <Input accessibleName="ผู้ถือครอง" placeholder="รหัสพนักงาน 8 หลัก" showClearIcon value={text.holder}
            onInput={e => setText({ ...text, holder: e.target.value.trim() })} onChange={() => onChange(text)} />
        </div>
      </div>
    </form>
  );
}
