import { Button, Dialog, Input, Label, List, ListItemStandard } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CountListItem, User } from '../../../shared/types.ts';
import type { KeptLine } from '../../offline/store.ts';
import { PhotoButton } from '../../PhotoButton.tsx';
import type { Work } from './kept.ts';
import { lineFor } from './lines.ts';
import { joined } from './parts.tsx';

const MOST = 6;
function find(items: CountListItem[], text: string) {
  const words = text.toLowerCase().split(/\s+/).filter(Boolean);
  const has = (i: CountListItem) => words.every(w => `${i.serialNo} ${i.tagNo} ${i.name}`.toLowerCase().includes(w));
  return words.length ? items.filter(has) : [];
}

/** For a label that is gone or cannot be read, and for things nobody knows. A photo takes the place of the scan.
 *  insteadOf: the line was wrong, this thing is another one. What is said here takes its place. */
export function NoLabel({ open, insteadOf, user, work, onLine, onClose }: {
  open: boolean; insteadOf?: KeptLine; user: User; work: Work;
  onLine: (line: KeptLine, photo: Blob) => Promise<void>; onClose: () => void;
}) {
  const [text, setText] = useState('');
  const [picked, setPicked] = useState<CountListItem | 'new'>();
  const item = picked === 'new' ? undefined : picked;
  const others = work.list.items.filter(i => i.itemId !== insteadOf?.itemId);
  function close() {
    setText('');
    setPicked(undefined);
    onClose();
  }
  async function save(photo: Blob) {
    const note = item ? undefined : text.trim();
    await onLine(lineFor(user, work, item, { method: 'รูป', note, recountOf: insteadOf?.lineId }), photo);
    close();
  }
  return (
    <Dialog open={open} stretch headerText={insteadOf ? 'ไม่ใช่ชิ้นนี้' : 'ของที่ไม่มีป้าย'} onClose={close} footer={
      <div className="ask-buttons">
        <Button onClick={picked ? () => setPicked(undefined) : close}>{picked ? 'กลับ' : 'ปิด'}</Button>
        {picked && <PhotoButton main onPhoto={save} disabled={!text.trim()}>ถ่ายรูปแล้วบันทึก</PhotoButton>}
      </div>}>
      <div className="count-ask">
        {insteadOf && !picked && <p>บันทึก {insteadOf.name} ผิด ของที่อยู่ตรงหน้าคือชิ้นไหน</p>}
        {!picked && <Search items={others} text={text} onText={setText} onPick={setPicked} />}
        {picked === 'new' && <Describe text={text} onText={setText} />}
        {item && <>
          <b>{item.name}</b>
          <p>{joined([item.tagNo, item.serialNo && `serial ${item.serialNo}`])}</p>
          <p>ถ่ายให้เห็น serial number หรือทั้งชิ้นถ้าไม่มี</p>
        </>}
      </div>
    </Dialog>
  );
}

interface Words { text: string; onText: (text: string) => void }
function Search({ items, text, onText, onPick }: Words & { items: CountListItem[]; onPick: (i: CountListItem | 'new') => void }) {
  const found = find(items, text);
  return <>
    <Label for="find">ค้นจาก serial number เลขป้ายบางส่วน หรือชื่อ</Label>
    <Input id="find" value={text} placeholder="เช่น SW35 หรือ 0112" onInput={e => onText(e.target.value)} />
    {found.length > 0 && <List onItemClick={e => onPick(found[Number((e.detail.item as HTMLElement).dataset.n)])}>
      {found.slice(0, MOST).map((i, n) => (
        <ListItemStandard key={i.itemId} data-n={n} type="Navigation"
          text={i.name} description={joined([i.tagNo, i.serialNo])} />
      ))}
    </List>}
    {found.length > MOST && <p>ตรงกัน {found.length} ชิ้น พิมพ์เพิ่มเพื่อให้เหลือชิ้นเดียว</p>}
    {text.trim() && !found.length && <p>ไม่มีชิ้นนี้ในรายการ</p>}
    <Button onClick={() => onPick('new')}>ไม่อยู่ในรายการ บันทึกเป็นของที่เจอเพิ่ม</Button>
  </>;
}
const Describe = ({ text, onText }: Words) => <>
  <Label for="what" required>ของชิ้นนี้คืออะไร</Label>
  <Input id="what" value={text} maxlength={100} placeholder="เช่น เครื่องเจียร สีน้ำเงิน" onInput={e => onText(e.target.value)} />
  <p>ถ่ายให้เห็นทั้งชิ้น บัญชีสินทรัพย์จะสืบว่ามาจากไหน</p>
</>;
