// Where to, and for a handover to whom. Only places of the same plant: another plant is a matter of accounting.
import { Label, Option, Select, Text } from '@ui5/webcomponents-react';
import type { Asking, Person, Places } from '../../../shared/types.ts';
import { Receiver } from './Receiver.tsx';

/** location: undefined = not touched yet, '' = stays where it is. room: undefined = not chosen yet, NO_ROOM = in none of them.
 *  toArea: nobody holds it afterwards, the keeper takes it. */
export interface Target { person: Person | null; toArea: boolean; location?: string; room?: string }
export const NO_ROOM = '-';
interface Props {
  type: Asking; places: Places['locations']; rooms: string[]; location: string;
  target: Target; onChange: (t: Target) => void;
}

export function Destination({ type, places, rooms, location, target, onChange }: Props) {
  const handover = type === 'ส่งมอบ';
  return (
    <section className="card asking">
      {handover && <Receiver target={target} onChange={onChange} />}
      <Label for="location" required={!handover || target.toArea}>{handover ? 'ที่ตั้งหลังส่งมอบ' : 'ย้ายไปที่'}</Label>
      <Select id="location" value={location} onChange={e => onChange({ ...target, location: e.target.value, room: undefined })}>
        <Option value="">{handover && !target.toArea ? 'อยู่ที่เดิม' : 'เลือกที่ตั้ง'}</Option>
        {places.map(l => <Option key={l.location} value={l.location}>{`${l.location} ${l.name}`}</Option>)}
      </Select>
      {rooms.length > 0 && <><Label for="room" required>ห้อง</Label>
        <Select id="room" value={target.room ?? ''}
          onChange={e => onChange({ ...target, location, room: e.target.value || undefined })}>
          <Option value="">เลือกห้อง</Option>
          {rooms.map(r => <Option key={r} value={r}>{r}</Option>)}
          <Option value={NO_ROOM}>ไม่ระบุห้อง</Option>
        </Select></>}
      <Text>ย้ายข้ามโรงงาน ให้หัวหน้าแผนกแจ้งบัญชีสินทรัพย์ เพราะ cost center เปลี่ยนด้วย</Text>
    </section>
  );
}
