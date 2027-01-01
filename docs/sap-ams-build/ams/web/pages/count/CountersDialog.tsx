import { useState } from 'react';
import type { RoundArea, RoundSetup, RoundView } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import { Ask } from '../../Ask.tsx';
import { Strip, useLoad } from '../../ui.tsx';
import { Counters } from './RoundForm.tsx';

/** Somebody is ill on the day of the count: other people take the area, also after the start. */
export function CountersDialog({ round, area, onClose, onSaved }: {
  round: RoundView; area: RoundArea; onClose: () => void; onSaved: () => Promise<void>;
}) {
  const setup = useLoad(
    () => api.get<RoundSetup>(`/rounds/setup?plant=${round.plant}`), [round.plant]);
  const [names, setNames] = useState(area.counters);
  const [stay, setStay] = useState<string[]>([]);     // whom nobody may take off the list
  const staff = setup.data?.people ?? [];
  // whoever has left the company since the start is not among the staff, but he may have counted here
  const left = area.counters.map((userId, n) => ({ userId, name: area.counterNames[n] }))
    .filter(c => !staff.some(p => p.userId === c.userId));
  async function save() {
    const path = `/rounds/${round.roundNo}/areas/${area.location}/counters`;
    await api.post(path, { counters: names }).catch((e: ApiError) => {
      if (e.code === 'counter_has_counted') setStay(e.detail);
      throw e;
    });
    onClose();
    await onSaved();
  }
  return (
    <Ask title={`คนนับของ ${area.location}`} ok="บันทึก" ready={!!setup.data && names.length > 0}
      onOk={save} onClose={onClose}>
      {setup.error && <Strip design="Negative">{setup.error}</Strip>}
      <Counters location={area.location} people={[...staff, ...left]} chosen={names}
        disabled={!setup.data} onChange={setNames} />
      <p>{stay.length ? `ต้องอยู่ในรายชื่อต่อ ${stay.join(', ')}`
        : 'คนที่นับไปแล้วเอาออกไม่ได้ ให้เพิ่มคนใหม่ต่อท้าย'}</p>
      <p>
        ก่อนเอาชื่อใครออก ถามเขาก่อนว่านับไปแล้วหรือยัง ถ้าโทรศัพท์ของเขาไม่มีสัญญาณ ระบบยังไม่รู้
        และจะไม่รับรายการของเขาหลังจากนี้
      </p>
    </Ask>
  );
}
