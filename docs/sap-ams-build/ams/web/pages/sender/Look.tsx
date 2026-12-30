// The step in front of the thing. Where it stands is chosen first, and the scanned label proves that somebody stands there.
import { Button, Input, Label, RadioButton, Title } from '@ui5/webcomponents-react';
import { useEffect, useRef, useState } from 'react';
import type { ConflictCase, Seen } from '../../../shared/types.ts';
import { GoLink } from '../items/GoLink.tsx';
import { TagField } from '../requests/TagField.tsx';
import { valueText } from './differ.ts';

export type Side = 'AMS' | 'SAP';
type Props = { conflict: ConflictCase; busy: boolean; onSeen: (seen: Seen) => void };
export const Look = (props: Props) => props.conflict.about === 'ที่ตั้ง' ? <Place {...props} />
  : props.conflict.about === 'เลขป้าย' ? <Tag {...props} /> : <Serial {...props} />;

interface ChoiceProps<T> { title: string; choices: [T, string][]; chosen: T | null; onChoose: (choice: T) => void }
const Choice = <T extends string>({ title, choices, chosen, onChoose }: ChoiceProps<T>) => (
  <>
    <Title>{title}</Title>
    <div role="radiogroup" aria-label={title}>
      {choices.map(([value, text]) => (
        <div key={value} onClick={() => onChoose(value)}>
          <RadioButton name="choice" text={text} checked={value === chosen} onChange={() => onChoose(value)} wrappingType="Normal" />
        </div>
      ))}
    </div>
  </>
);

function Place({ conflict: c, busy, onSeen }: Props) {
  const [at, setAt] = useState<Side | 'other' | null>(null);
  const card = useRef<HTMLElement>(null);
  useEffect(() => { if (at) card.current!.scrollIntoView({ block: 'end' }); }, [at]);     // the next step appears below
  return (
    <section ref={card} className="card differ-look">
      <Choice title="ไปดูของแล้วเลือก" chosen={at} onChoose={setAt} choices={[
        ['AMS', `อยู่ที่ ${valueText(c, c.ams)}`], ['SAP', `อยู่ที่ ${valueText(c, c.sap)}`], ['other', 'อยู่ที่อื่น']]} />
      {at === 'other' && <p>
        ไม่ตรงทั้งสองระบบ ให้ <GoLink to={`/requests/new?item=${c.itemId}&type=ย้ายที่`}>เปิดคำขอย้าย</GoLink> ไปที่ที่เจอ
        เมื่อรับของแล้ว AMS จะส่งที่ใหม่เข้า SAP และเรื่องนี้จะปิดเอง
      </p>}
      {at && at !== 'other' && (c.tagNo
        ? <TagField main busy={busy} label="สแกนป้ายที่ติดอยู่กับของ" button="ตรวจ" onText={tag => onSeen({ place: at, tag })} />
        : <Button design="Emphasized" disabled={busy} onClick={() => onSeen({ place: at })}>เห็นของที่นี่แล้ว</Button>)}
    </section>
  );
}
const Tag = ({ busy, onSeen }: Props) => (
  <section className="card differ-look">
    <TagField main busy={busy} label="สแกนป้ายที่ติดอยู่กับของ" button="ตรวจ" onText={tag => onSeen({ tag })} />
  </section>
);
function Serial({ busy, onSeen }: Props) {
  const [serialNo, setSerialNo] = useState('');
  return (
    <section className="card differ-look">
      <Label for="serial">พิมพ์ตามแผ่นป้ายของผู้ผลิต</Label>
      <Input id="serial" value={serialNo} maxlength={30} onInput={e => setSerialNo(e.target.value)} />
      <Button design="Emphasized" disabled={busy || !serialNo.trim()} onClick={() => onSeen({ serialNo })}>บันทึกที่เห็น</Button>
    </section>
  );
}

/** Who holds a thing is on paper or known by asking. The head chooses, the button at the bottom does it. */
export const Paper = ({ conflict: c, chosen, onChoose }: {
  conflict: ConflictCase; chosen: Side | null; onChoose: (side: Side) => void;
}) => (
  <section className="card differ-look">
    <Choice title="ดูใบส่งมอบล่าสุดหรือถามคนที่ถือ แล้วเลือก" chosen={chosen} onChoose={onChoose} choices={[
      ['AMS', `${valueText(c, c.ams)} ตาม AMS`], ['SAP', `${valueText(c, c.sap)} ตาม SAP`]]} />
  </section>
);
