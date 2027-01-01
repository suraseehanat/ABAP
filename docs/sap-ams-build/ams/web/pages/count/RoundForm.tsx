import { Button, CheckBox, Dialog, Label, MultiComboBox, MultiComboBoxItem, Option, Select } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { RoundSetup, RoundView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useAction, useLoad } from '../../ui.tsx';

/** Opens a round, or changes the areas and counters of one that has not started. */
export function RoundForm({ round, onClose, onSaved }: {
  round?: RoundView; onClose: () => void; onSaved: (no: string) => void;
}) {
  const [plant, setPlant] = useState(round?.plant ?? '1000');
  const setup = useLoad(() => api.get<RoundSetup>(`/rounds/setup?plant=${plant}`), [plant]);
  const [counters, setCounters] = useState<Record<string, string[]>>(
    Object.fromEntries(round?.areas.map(a => [a.location, a.counters]) ?? []));
  const [ticked, setTicked] = useState<Record<string, boolean>>({});     // by hand
  const { busy, error, run } = useAction();
  const areas = setup.data?.areas ?? [];
  /** Nobody has touched it: then as the round was saved. A new round starts with all areas. */
  const counted = (l: string) => ticked[l] ?? (!round || round.areas.some(a => a.location === l));

  const save = () => run(async () => {
    const chosen = areas.map(a => a.location).filter(counted);
    const body = { plant, roundNo: round?.roundNo, areas: chosen.map(l => ({ location: l, counters: counters[l] ?? [] })) };
    onSaved((await api.post<{ roundNo: string }>('/rounds', body)).roundNo);
  });
  return (
    <Dialog open headerText={round ? `พื้นที่และคนนับของ ${round.roundNo}` : 'เปิดรอบตรวจนับ'} onClose={onClose} footer={
      <div className="ask-buttons">
        <Button onClick={onClose}>ยกเลิก</Button>
        <Button design="Emphasized" disabled={busy || !setup.data} onClick={save}>{busy ? 'กำลังบันทึก' : 'บันทึก'}</Button>
      </div>}>
      <div className="count-ask count-round-form">
        {(error || setup.error) && <Strip design="Negative">{error || setup.error}</Strip>}
        <Label for="plant">โรงงาน</Label>
        <Select id="plant" value={plant} disabled={!!round} onChange={e => setPlant(e.detail.selectedOption.value!)}>
          {(setup.data?.plants ?? []).map(p => <Option key={p.plant} value={p.plant}>{p.plant} {p.name}</Option>)}
        </Select>
        <p>เลือกคนนับพื้นที่ละสองคน อย่างน้อยหนึ่งคนมาจากแผนกอื่น</p>
        {areas.map(({ location: l, items }) => (
          <div key={l} className="count-area-form">
            <CheckBox text={`${l} ${items} ชิ้น`} accessibleName={`นับพื้นที่ ${l}`} checked={counted(l)}
              onChange={() => setTicked({ ...ticked, [l]: !counted(l) })} />
            <Counters location={l} people={setup.data!.people} chosen={counters[l] ?? []}
              disabled={!counted(l)}
              onChange={names => setCounters(all => ({ ...all, [l]: names }))} />
          </div>
        ))}
      </div>
    </Dialog>
  );
}
export const Counters = ({ location, people, chosen, disabled, onChange }: {
  location: string; people: RoundSetup['people']; chosen: string[]; disabled: boolean; onChange: (names: string[]) => void;
}) => (
  <MultiComboBox accessibleName={`คนนับ ${location}`} placeholder="เลือกคนนับ" disabled={disabled} selectedValues={chosen}
    onSelectionChange={e => onChange(e.detail.items.map(i => i.value!))}>
    {people.map(p => <MultiComboBoxItem key={p.userId} value={p.userId} text={p.name} />)}
  </MultiComboBox>
);
