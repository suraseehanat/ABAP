// Where to, and for a handover to whom. Only places of the same plant: another plant is a matter of accounting.
import { Label, Option, Select, Text } from '@ui5/webcomponents-react';
import type { Asking, Person, Places } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useLoad } from '../../ui.tsx';
import { Receiver } from './Receiver.tsx';

/** location: undefined = not touched yet, '' = stays where it is. toArea: nobody holds it afterwards, the keeper takes it. */
export interface Target { person: Person | null; toArea: boolean; location?: string; room?: string }
interface Props { type: Asking; plant: string; location: string; target: Target; onChange: (t: Target) => void }

export function Destination({ type, plant, location, target, onChange }: Props) {
  const { data, error } = useLoad(() => api.get<Places>('/places'));
  const places = data?.locations.filter(l => l.plant === plant) ?? [];
  const rooms = places.find(l => l.location === location)?.rooms ?? [];
  const handover = type === 'ส่งมอบ';
  return (
    <section className="card asking">
      {error && <Strip design="Negative">{error}</Strip>}
      {handover && <Receiver target={target} onChange={onChange} />}
      <Label for="location" required={!handover || target.toArea}>{handover ? 'ที่ตั้งหลังส่งมอบ' : 'ย้ายไปที่'}</Label>
      <Select id="location" value={location} onChange={e => onChange({ ...target, location: e.target.value, room: '' })}>
        <Option value="">{handover && !target.toArea ? 'อยู่ที่เดิม' : 'เลือกที่ตั้ง'}</Option>
        {places.map(l => <Option key={l.location} value={l.location}>{`${l.location} ${l.name}`}</Option>)}
      </Select>
      {rooms.length > 0 && <><Label for="room">ห้อง</Label>
        <Select id="room" value={target.room ?? ''} onChange={e => onChange({ ...target, location, room: e.target.value })}>
          <Option value="">ไม่ระบุห้อง</Option>
          {rooms.map(r => <Option key={r} value={r}>{r}</Option>)}
        </Select></>}
      <Text>ไปโรงงานอื่นขอที่นี่ไม่ได้ เพราะต้องเปลี่ยน cost center ด้วย ให้หัวหน้าแผนกแจ้งบัญชีสินทรัพย์</Text>
    </section>
  );
}
