// After printing: stick the new label on, scan it to see that it is the right one, and take the photo that ends the matter.
import '@ui5/webcomponents-icons/dist/print.js';
import { Button, Text } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import { LABEL_PHOTO, type TagRow } from '../../../shared/types.ts';
import { sendPhoto } from '../../photo.ts';
import { go } from '../../router.ts';
import { Scanner, signal } from '../../Scanner.tsx';
import { Card, Page, Strip, useAction } from '../../ui.tsx';
import { PhotoButton } from './PhotoButton.tsx';
import { photoPath } from './ProofForm.tsx';
import { Sheet, sheetReady } from './Sheet.tsx';

export function NewCopy({ label, error: loadError, onDone }: { label: TagRow; error?: string; onDone: () => void }) {
  const [step, setStep] = useState<'print' | 'scan' | 'photo'>('print');
  const [wrong, setWrong] = useState('');
  const { busy, error, run } = useAction();

  const check = (text: string) => {
    const tag = tagFromScan(text), right = tag === label.tagNo;
    signal(right);
    setWrong(right ? '' : tag ? `ป้ายที่สแกนคือ ${tag} ไม่ใช่ ${label.tagNo} ลอกออกแล้วหาใบที่ถูก` : say('not_ours'));
    if (right) setStep('photo');
  };
  const save = (photo: Promise<Blob>) => run(async () => {
    await sendPhoto(photoPath(label, LABEL_PHOTO.stuck), await photo);
    onDone();
  });

  if (label.photoOn) return (
    <Page footer={<Button design="Emphasized" onClick={() => go(`/items/${label.itemId}`)}>เปิดหน้าเครื่อง</Button>}>
      <Strip design="Positive">
        ติดป้าย {label.tagNo} ใบที่ {label.copyNo} แล้ว มีรูปเก็บไว้แล้ว
      </Strip>
    </Page>
  );
  if (step === 'print') return (
    <Page error={error} footer={<>
      <Button icon="print" onClick={() => run(async () => { await sheetReady(); window.print(); })}>พิมพ์</Button>
      <Button design="Emphasized" onClick={() => setStep('scan')}>ติดแล้ว สแกนป้ายใหม่</Button>
    </>}>
      <Card title={`ป้ายใบที่ ${label.copyNo}`}>
        <div className="tag-steps">
          <Sheet labels={[label]} paper="roll" />
          <Text>พิมพ์จากโทรศัพท์เครื่องนี้ หรือเปิด พิมพ์ป้าย ที่คอมพิวเตอร์ แล้วเลือกจากรายการ พิมพ์แล้ว</Text>
          <Text>ลอกใบเดิมออกก่อนติดใบใหม่ อย่าให้เครื่องเดียวมีสองใบ</Text>
        </div>
      </Card>
    </Page>
  );
  return (
    <Page error={wrong || error || loadError} busy={busy} footer={step === 'photo' &&
      <PhotoButton design="Emphasized" disabled={busy} onPhoto={save}>{busy ? 'กำลังเก็บรูป' : 'ถ่ายรูปหลังติด'}</PhotoButton>}>
      {step === 'scan'
        ? <Scanner onRead={check} onProblem={code => { setWrong(say(code)); setStep('photo'); }} />
        : <Card title={wrong ? 'ถ่ายรูปป้ายที่ติดแล้ว' : 'ป้ายถูกเครื่อง'}>
          <Text>ถ่ายให้เห็นเลขป้ายกับ serial number ในรูปเดียว ถ้าอยู่ห่างกัน ให้เห็นเลขป้ายกับตัวเครื่อง</Text>
        </Card>}
    </Page>
  );
}
