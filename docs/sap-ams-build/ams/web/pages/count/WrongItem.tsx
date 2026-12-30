import { Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { tagFromScan } from '../../../shared/tag.ts';
import { COUNT_FILE, type CountFollow } from '../../../shared/types.ts';
import { ApiError } from '../../api.ts';
import { Ask } from '../../Ask.tsx';
import { place } from '../../ui.tsx';
import { attach, otherItem } from './evidence.ts';
import { PickFile } from './parts.tsx';

/** A counter has written down the wrong item. The keeper has been there and says what the thing really is, with a photo.
 *  After that nobody has seen the item of the wrong line, so it has to be looked for. */
export function WrongItem({ f, roundNo, onClose, onSaved }: {
  f: CountFollow; roundNo: string; onClose: () => void; onSaved: () => Promise<void>;
}) {
  const [tag, setTag] = useState('');
  const [note, setNote] = useState('');
  const [photo, setPhoto] = useState<File>();
  const [lineId, setLineId] = useState('');           // stored already, only the photo did not get through
  async function save() {
    const tagNo = tag.trim() ? tagFromScan(tag) : null;
    if (tag.trim() && !tagNo) throw new ApiError('bad_number');
    const id = lineId || await otherItem(roundNo, f, tagNo, note.trim());
    setLineId(id);
    await attach(id, COUNT_FILE.seen, photo!);
    await onSaved();
  }
  return (
    <Ask title="ไม่ใช่ชิ้นนี้" ok="บันทึก" ready={!!photo && !!(tag.trim() || note.trim())} onOk={save} onClose={onClose}>
      <p>คนนับบันทึกว่าเจอ {f.name} ที่ {place(f.found)} ของที่อยู่ตรงนั้นจริง ๆ คืออะไร</p>
      <Label for="other-tag">เลขป้าย ถ้ามี</Label>
      <Input id="other-tag" value={tag} placeholder="เช่น TC-MC-0012" onInput={e => setTag(e.target.value)} />
      <Label for="other-name">ถ้าไม่มีป้าย บอกว่าเป็นของอะไร</Label>
      <Input id="other-name" value={note} maxlength={100} onInput={e => setNote(e.target.value)} />
      <PickFile onPick={setPhoto}>{photo?.name ?? 'แนบรูปของชิ้นนั้น'}</PickFile>
    </Ask>
  );
}
