import { Button, Icon, SegmentedButton, SegmentedButtonItem, Title } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-icons/dist/accept.js';
import '@ui5/webcomponents-icons/dist/alert.js';
import '@ui5/webcomponents-icons/dist/error.js';
import '@ui5/webcomponents-icons/dist/question-mark.js';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import type { CountFind, CountScan, User } from '../../../shared/types.ts';
import { send } from '../../offline/send.ts';
import { keepPhoto, type KeptLine } from '../../offline/store.ts';
import { PhotoButton } from '../../PhotoButton.tsx';
import { place, time } from '../../ui.tsx';
import type { Work } from './kept.ts';
import { lineFor } from './lines.ts';
import { joined } from './parts.tsx';

const LOOK = {
  'ตรง': ['good', 'accept'], 'ผิดที่': ['warn', 'alert'], 'นอกทะเบียน': ['warn', 'question-mark'], 'หาไม่เจอ': ['bad', 'error'],
};
const CONDITIONS = ['ใช้งานอยู่', 'ไม่ได้ใช้', 'ชำรุด'] as const;

/** The result of the last scan, readable from an arm's length, and what the counter can add to it. */
export function LastScan({ user, work, line, again, onLine, onWrong }: {
  user: User; work: Work; line: KeptLine; again: boolean; onLine: (l: KeptLine) => Promise<void>; onWrong: () => void;
}) {
  const item = work.list.items.find(i => i.itemId === line.itemId);
  const [look, icon] = line.refused ? LOOK['หาไม่เจอ'] : LOOK[line.result];
  const [taken, setTaken] = useState(line.method === 'รูป' ? 1 : 0);
  async function take(photo: Blob) {
    await keepPhoto(line, photo);
    setTaken(taken + 1);
    send(user).catch(() => { });
  }
  // a line is never changed: saying something else about the same thing is a new line
  const sayMore = (more: Partial<CountScan>) => onLine(lineFor(user, work, item, { ...line, ...more }));
  const unknown = line.result === 'นอกทะเบียน' && line.tagNo && !line.recountOf;
  const finds = unknown ? work.list.finds.filter(f => f.location === line.location) : [];
  const facts = [
    line.tagNo ?? 'ไม่มีป้าย', item?.serialNo && `serial ${item.serialNo}`, item?.itemStatus !== 'พร้อมใช้' && item?.itemStatus,
    again && `นับแล้วเมื่อ ${time(line.countedAt).slice(-5)}`, taken > 0 && `${taken} รูป`,
  ];
  return (
    <section className={`count-result ${look}`} aria-live="polite">
      <Icon name={icon} />
      <div className="count-what">
        <Title size="H2">{line.refused ? 'ไม่ได้บันทึก' : line.result}</Title>
        {!line.refused && <PhotoButton onPhoto={take}>ถ่ายรูป</PhotoButton>}
      </div>
      <div className="count-name">
        <b>{line.name}</b>
        {item && !line.refused && <Button design="Transparent" onClick={onWrong}>ไม่ใช่ชิ้นนี้</Button>}
      </div>
      <small>{joined(facts)}</small>
      {line.refused ? <p>{say(line.refused)}</p> : <>
        {line.result === 'ผิดที่' && item && <p>รายการบอกว่าอยู่ {place(item)} บันทึกแล้ว ไม่ต้องยกกลับ</p>}
        {line.hint && <p>{say(line.hint)}</p>}
        {line.method === 'รูป' && item?.tagNo && <p>บอกผู้ดูแลพื้นที่ให้พิมพ์ป้ายแทน</p>}
        {finds.length > 0 && <Finds finds={finds} onPick={recountOf => sayMore({ recountOf })} />}
        {line.tagNo && <Condition now={line.condition} onChange={condition => sayMore({ condition })} />}
      </>}
    </section>
  );
}

/** Accounting uses this at the end of the year, when it looks for machines that have lost value. */
function Condition({ now, onChange }: { now: CountScan['condition']; onChange: (c: CountScan['condition']) => void }) {
  const change = (item: HTMLElement) => onChange(CONDITIONS[Number(item.dataset.n)]);
  return (
    <SegmentedButton accessibleName="สภาพ" onSelectionChange={e => change(e.detail.selectedItems[0])}>
      {CONDITIONS.map((c, n) => <SegmentedButtonItem key={c} data-n={n} selected={c === now}>{c}</SegmentedButtonItem>)}
    </SegmentedButton>
  );
}
/** A thing without a label was found earlier and has one now. Only a person can say that it is the same thing. */
const Finds = ({ finds, onPick }: { finds: CountFind[]; onPick: (lineId: string) => void }) => (
  <div className="count-finds">
    <p>เป็นของที่เจอตอนไม่มีป้ายหรือไม่</p>
    {finds.map(f => <Button key={f.lineId} onClick={() => onPick(f.lineId)}>ใช่ คือ {f.note} ({place(f)})</Button>)}
  </div>
);
