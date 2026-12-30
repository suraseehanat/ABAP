// Who gets the thing: a person with a login, or the area when nobody holds it any more.
import { Button, Input, Label, List, ListItemStandard, RadioButton, Text } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { Person } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useAction } from '../../ui.tsx';
import type { Target } from './Destination.tsx';

export function Receiver({ target, onChange }: { target: Target; onChange: (t: Target) => void }) {
  const choose = (toArea: boolean) => onChange({ ...target, toArea, location: undefined });    // the usual place is another one
  return (
    <>
      <Label required>ส่งมอบให้</Label>
      <div>
        <RadioButton name="to" text="พนักงาน" checked={!target.toArea} onChange={() => choose(false)} />
        <RadioButton name="to" text="พื้นที่ ไม่มีคนถือ" checked={target.toArea} onChange={() => choose(true)} />
      </div>
      {!target.toArea && (target.person
        ? <div className="line">
          <b>{target.person.name}</b>
          <Button design="Transparent" onClick={() => onChange({ ...target, person: null })}>เปลี่ยนคน</Button>
        </div>
        : <PersonSearch onChoose={person => onChange({ ...target, person })} />)}
    </>
  );
}

function PersonSearch({ onChoose }: { onChoose: (person: Person) => void }) {
  const [name, setName] = useState('');
  const [found, setFound] = useState<Person[]>();
  const { busy, error, run } = useAction();
  const find = () => run(async () => setFound(await api.get<Person[]>('/people?' + new URLSearchParams({ q: name.trim() }))));
  return (
    <>
      <form className="typed" onSubmit={e => { e.preventDefault(); find(); }}>
        <Label for="person">ชื่อหรือรหัสพนักงาน</Label>
        <Input id="person" value={name} placeholder="10000074" onInput={e => setName(e.target.value)} />
        <Button type="Submit" disabled={busy || !name.trim()}>ค้นหา</Button>
      </form>
      {error && <Strip design="Negative">{error}</Strip>}
      {found?.length === 0 && <Text>ไม่พบคนนี้ใน AMS ผู้รับต้องมีชื่อใน AMS จึงจะกดรับได้ แจ้งผู้ดูแลระบบ AMS</Text>}
      <List onItemClick={e => onChoose(found!.find(p => p.employeeNo === (e.detail.item as HTMLElement).dataset.no)!)}>
        {found?.map(p => <ListItemStandard key={p.employeeNo} data-no={p.employeeNo} text={p.name} description={p.employeeNo} />)}
      </List>
    </>
  );
}
