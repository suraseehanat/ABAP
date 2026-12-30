import { Button } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-icons/dist/camera.js';
import { useRef, type ReactNode } from 'react';
import { shrink } from './photo.ts';
import { Strip, useAction } from './ui.tsx';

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
