// Small parts of the counting pages.
import { Button, FileUploader } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-icons/dist/camera.js';
import { useRef, type ReactNode } from 'react';
import type { User } from '../../../shared/types.ts';
import { send } from '../../offline/send.ts';
import { shrink } from '../../photo.ts';
import { Strip, useAction } from '../../ui.tsx';
import { useOnline, useQueue } from './kept.ts';

export const joined = (parts: unknown[], by = ' · ') => parts.filter(Boolean).join(by);

/** Opens the camera of the phone for one picture. onPhoto gets it small enough to store and to send. */
export function PhotoButton({ children, onPhoto, disabled, main }: {
  children: ReactNode; onPhoto: (photo: Blob) => Promise<unknown>; disabled?: boolean; main?: boolean;
}) {
  const input = useRef<HTMLInputElement>(null);
  const { busy, error, run } = useAction();
  function take(field: HTMLInputElement) {
    const file = field.files?.[0];
    field.value = '';                                 // the same picture may be chosen again after an error
    if (file) run(async () => onPhoto(await shrink(file)));
  }
  return (
    <>
      <Button icon="camera" design={main ? 'Emphasized' : 'Default'} disabled={disabled || busy}
        onClick={() => input.current!.click()}>
        {busy ? 'กำลังเก็บรูป' : children}
      </Button>
      <input ref={input} type="file" accept="image/*" capture="environment" hidden onChange={e => take(e.target)} />
      {error && <Strip design="Negative">{error}</Strip>}
    </>
  );
}

/** A paper from the computer: a photo or a PDF. */
export function PickFile({ children, onPick }: { children: ReactNode; onPick: (file: File) => void }) {
  const pick = (files: FileList | null) => { if (files?.[0]) onPick(files[0]); };
  return (
    <FileUploader hideInput accept="image/jpeg,image/png,application/pdf" onChange={e => pick(e.detail.files)}>
      <Button>{children}</Button>
    </FileUploader>
  );
}

/** Tells the counter what still lies on the phone. Nothing on the phone, nothing on the screen. */
export function QueueStrip({ user, short }: { user: User; short?: boolean }) {
  const online = useOnline();
  const queue = useQueue(user);
  const { busy, run } = useAction();
  if (!queue || (!queue.waiting && !queue.photos)) return null;
  const what = joined([queue.waiting && `${queue.waiting} รายการ`, queue.photos && `${queue.photos} รูป`], ' กับ ');
  const offline = !online || queue.problem === 'offline';
  if (short) return <p className="count-queued">{offline ? `ไม่มีสัญญาณ เก็บไว้ในโทรศัพท์ ${what}` : `กำลังส่ง ${what}`}</p>;
  return (
    <div className="count-queue">
      <Strip design={offline ? 'Critical' : 'Information'}>
        {offline ? `ไม่มีสัญญาณ เก็บไว้ในโทรศัพท์ ${what} จะส่งเองเมื่อมีสัญญาณ` : `ยังไม่ได้ส่ง ${what}`}
      </Strip>
      <Button design="Transparent" disabled={busy} onClick={() => run(() => send(user))}>
        {busy ? 'กำลังส่ง' : 'ส่งตอนนี้'}
      </Button>
    </div>
  );
}
