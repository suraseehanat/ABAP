// Before a second copy is printed: show that this is the machine, say what happened, keep a photo of the old label.
import { Button, Input, Label, SegmentedButton, SegmentedButtonItem } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { LABEL_PHOTO, type ItemPage, type PrintReason, type TagRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { sendPhoto } from '../../photo.ts';
import { Card, Page, place, useAction, useLoad } from '../../ui.tsx';
import { PhotoButton } from './PhotoButton.tsx';

export const photoPath = (l: TagRow, kind: string) => `/items/${l.itemId}/files?kind=${encodeURIComponent(kind)}`;

export function ProofForm({ label, onPrinted }: { label: TagRow; onPrinted: () => void }) {
  const [serialNo, setSerialNo] = useState('');
  const [witness, setWitness] = useState('');
  const [reason, setReason] = useState<PrintReason>('ไหม้');
  const [photo, setPhoto] = useState<Blob | null>(null);
  const { busy, error, run } = useAction();
  const needsPhoto = reason === 'ไหม้';               // a label that fell off is not there to be photographed
  const ready = (label.hasSerial ? serialNo : witness).trim() && (photo || !needsPhoto);

  const print = () => run(async () => {
    // printing first: it checks the proof, and asked again after a lost answer it is still the same copy
    await api.post('/labels/print', { tags: [label.tagNo], reason, serialNo, witness });
    if (photo && needsPhoto) await sendPhoto(photoPath(label, LABEL_PHOTO.old), photo);
    onPrinted();
  });
  return (
    <Page error={error} busy={busy} footer={
      <Button design="Emphasized" disabled={!ready || busy} onClick={print}>ออกป้ายใบที่ {label.copyNo + 1}</Button>}>
      <Card title={label.name!} rows={[['เลขป้าย', label.tagNo], ['ที่ตั้ง', place(label)]]} />
      <Card title="พิสูจน์ว่าเป็นชิ้นนี้">
        <div className="tag-steps">
          {label.hasSerial ? <>
            <Label for="serial" required>Serial number ที่อ่านจากเครื่อง</Label>
            <Input id="serial" value={serialNo} onInput={e => setSerialNo(e.target.value)} />
          </> : <>
            <OldPhoto itemId={label.itemId!} />
            <Label for="witness" required>คนที่ช่วยยืนยัน</Label>
            <Input id="witness" value={witness} maxlength={40} onInput={e => setWitness(e.target.value)} />
          </>}
        </div>
      </Card>
      <Card title="สาเหตุ">
        <div className="tag-steps">
          <SegmentedButton accessibleName="สาเหตุ"
            onSelectionChange={e => setReason(e.detail.selectedItems[0].dataset.reason as PrintReason)}>
            <SegmentedButtonItem data-reason="ไหม้" selected={reason === 'ไหม้'}>ไหม้ อ่านไม่ออก</SegmentedButtonItem>
            <SegmentedButtonItem data-reason="หลุด" selected={reason === 'หลุด'}>หลุดหาย</SegmentedButtonItem>
          </SegmentedButton>
          {needsPhoto &&
            <PhotoButton onPhoto={p => run(async () => setPhoto(await p))}>{photo ? 'ถ่ายใหม่' : 'ถ่ายรูปป้ายเดิม'}</PhotoButton>}
          {needsPhoto && photo && <img src={URL.createObjectURL(photo)} alt="ป้ายเดิม" />}
        </div>
      </Card>
    </Page>
  );
}

/** Things without a serial number, 50 chairs for example, are compared with the photo from the day the label was stuck on. */
function OldPhoto({ itemId }: { itemId: string }) {
  const { data } = useLoad(() => api.get<ItemPage>(`/items/${itemId}`), [itemId]);
  if (!data) return null;
  if (!data.photo) return <Label>AMS ไม่มีรูปเดิมของชิ้นนี้ ให้คนที่ใช้อยู่ช่วยดู</Label>;
  return <><Label>เทียบกับรูปเดิม</Label><img src={`/api/files/${data.photo}`} alt="รูปเดิม" /></>;
}
