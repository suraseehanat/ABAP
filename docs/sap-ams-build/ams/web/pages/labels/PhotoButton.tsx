import { Button } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-icons/dist/camera.js';
import { useRef, type ComponentProps, type ReactNode } from 'react';
import { shrink } from '../../photo.ts';

interface Props extends ComponentProps<typeof Button> { children: ReactNode; onPhoto: (photo: Promise<Blob>) => void }

/** Opens the camera app of the phone and hands over a photo that is already small enough to send. */
export function PhotoButton({ children, onPhoto, ...button }: Props) {
  const input = useRef<HTMLInputElement>(null);
  return (
    <>
      <Button icon="camera" {...button} onClick={() => input.current!.click()}>{children}</Button>
      <input ref={input} type="file" accept="image/*" capture="environment" hidden aria-label={String(children)}
        onChange={e => { if (e.target.files![0]) onPhoto(shrink(e.target.files![0])); e.target.value = ''; }} />
    </>
  );
}
