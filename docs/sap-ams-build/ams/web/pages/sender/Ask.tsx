import { Button, Dialog } from '@ui5/webcomponents-react';
import type { ReactNode } from 'react';
import { Strip, useAction } from '../../ui.tsx';

/** A question before something happens. It stays open and says why when the server does not agree. */
export function Ask({ title, ok, ready = true, onOk, onClose, children }: {
  title: string; ok: string; ready?: boolean; onOk: () => Promise<unknown>; onClose: () => void; children: ReactNode;
}) {
  const { busy, error, run } = useAction();
  return (
    <Dialog open headerText={title} onClose={onClose} footer={
      <div className="queue-buttons">
        <Button onClick={onClose}>กลับ</Button>
        <Button design="Emphasized" disabled={busy || !ready} onClick={() => run(onOk)}>{busy ? 'กำลังบันทึก' : ok}</Button>
      </div>}>
      <div className="queue-ask">
        {error && <Strip design="Negative">{error}</Strip>}
        {children}
      </div>
    </Dialog>
  );
}
