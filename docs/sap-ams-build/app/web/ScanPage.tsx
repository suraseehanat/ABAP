import '@ui5/webcomponents-icons/dist/bar-code.js';
import { BarcodeScannerDialog, Bar, Button, Input, Label, MessageStrip, Title } from '@ui5/webcomponents-react';
import { useRef, useState } from 'react';
import { tagFromScan } from '../shared/tag.ts';
import type { Machine } from '../shared/types.ts';
import { ApiError, getByTag, text } from './api.ts';

export function ScanPage({ onFound }: { onFound: (m: Machine) => void }) {
  const [camera, setCamera] = useState(false);
  const [typed, setTyped] = useState('');
  const [problem, setProblem] = useState('');
  const [waiting, setWaiting] = useState(false);
  const busy = useRef(false);                 // the scanner reports the same label several times a second
  const closed = useRef(() => { });

  async function open(scanned: string, from: 'camera' | 'keyboard') {
    if (busy.current) return;
    busy.current = true;
    setWaiting(true);
    const cameraOff = from === 'camera' ? new Promise<void>(done => { closed.current = done; }) : null;
    setCamera(false);
    setProblem('');
    try {
      const tag = tagFromScan(scanned);
      if (!tag) throw new ApiError(from === 'camera' ? 'not_ours' : 'bad_number');
      const machine = await getByTag(tag);
      await cameraOff;                        // leaving this page earlier would keep the camera on
      onFound(machine);
    } catch (e) {
      setProblem(text(e));
    } finally {
      busy.current = false;
      setWaiting(false);
    }
  }

  // ask for the camera ourselves first: only then can we tell the user why it did not start
  async function startCamera() {
    setProblem('');
    try {
      const stream = await navigator.mediaDevices.getUserMedia({ video: { facingMode: 'environment' } });
      stream.getTracks().forEach(t => t.stop());
      if (!busy.current) setCamera(true);
    } catch (e) {
      const denied = (e as Error).name === 'NotAllowedError';
      setProblem(text(new ApiError(denied ? 'camera_denied' : 'camera')));
    }
  }

  return (
    <div className="page">
      <Bar design="Header"><Title level="H5">สแกนป้าย</Title></Bar>
      <main>
        {problem && <MessageStrip design="Negative" hideCloseButton>{problem}</MessageStrip>}
        <div className="start">
          <Title level="H3">ป้ายอยู่ตรงหน้าไหม</Title>
          <Button design="Emphasized" icon="bar-code" disabled={waiting} onClick={startCamera}>
            {waiting ? 'กำลังเปิด' : 'สแกนป้าย'}
          </Button>
        </div>
        <form className="typed" onSubmit={e => { e.preventDefault(); open(typed, 'keyboard'); }}>
          <Label for="tag">หรือพิมพ์เลขป้าย ถ้า QR ขาดหรือกล้องใช้ไม่ได้</Label>
          <Input id="tag" value={typed} placeholder="TC-MC-0012" onInput={e => setTyped(e.target.value)} />
          <Button type="Submit" disabled={!typed.trim() || waiting || camera}>เปิด</Button>
        </form>
      </main>
      <BarcodeScannerDialog
        open={camera}
        onClose={() => { setCamera(false); closed.current(); }}
        onScanSuccess={e => open(e.detail.text, 'camera')}
      />
    </div>
  );
}
