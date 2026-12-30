import { Button, Dialog, Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { COUNT_FILE } from '../../../shared/types.ts';
import { Strip, useAction } from '../../ui.tsx';
import { attach, confirmItem } from './evidence.ts';
import { PickFile } from './parts.tsx';

/** For items that are not in the plant: the repair receipt or the loan paper takes the place of the scan. */
export function PaperDialog({ roundNo, itemId, name, recountOf, onClose, onSaved }: {
  roundNo: string; itemId: string; name: string; recountOf?: string; onClose: () => void; onSaved: () => Promise<void>;
}) {
  const [note, setNote] = useState('');
  const [file, setFile] = useState<File>();
  const { busy, error, run } = useAction();
  const save = () => run(async () => {
    const lineId = await confirmItem(roundNo, itemId, { method: 'เอกสาร', note, recountOf });
    if (file) await attach(lineId, COUNT_FILE.paper, file);
    await onSaved();
    onClose();
  });
  return (
    <Dialog open headerText="ยืนยันด้วยเอกสาร" onClose={onClose} footer={
      <div className="count-buttons">
        <Button onClick={onClose}>กลับ</Button>
        <Button design="Emphasized" disabled={busy || !note.trim()} onClick={save}>{busy ? 'กำลังบันทึก' : 'บันทึก'}</Button>
      </div>}>
      <div className="count-ask">
        {error && <Strip design="Negative">{error}</Strip>}
        <b>{name}</b>
        <Label for="paper" required>ชื่อและเลขที่เอกสาร</Label>
        <Input id="paper" value={note} maxlength={200} placeholder="เช่น ใบรับซ่อม SR-1182"
          onInput={e => setNote(e.target.value)} />
        <PickFile onPick={setFile}>{file?.name ?? 'แนบรูปหรือ PDF ของเอกสาร'}</PickFile>
        <p>ของที่ยืนยันด้วยเอกสารอย่างเดียว ระบบไม่ส่งวันที่นับเข้า SAP เพราะไม่มีใครเห็นของ</p>
      </div>
    </Dialog>
  );
}
