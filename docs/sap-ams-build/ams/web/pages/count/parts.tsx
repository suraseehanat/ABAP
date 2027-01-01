// Small parts of the counting pages.
import { Button, FileUploader } from '@ui5/webcomponents-react';
import type { ReactNode } from 'react';
import { say } from '../../../shared/messages.ts';
import type { User } from '../../../shared/types.ts';
import { send } from '../../offline/send.ts';
import type { PageDef, PageProps } from '../../pages.ts';
import { Page, Strip, useAction } from '../../ui.tsx';
import { useOnline, useQueue, type Queue } from './kept.ts';

export const joined = (parts: unknown[], by = ' · ') => parts.filter(Boolean).join(by);

/** Over plain http a browser gives no camera, keeps no copy of the app and makes no number for a line.
 *  Whoever wants to count has to know that at the door, not after the first scan. */
export const onlyHttps = (Counting: PageDef['el']) => (props: PageProps) => isSecureContext
  ? <Counting {...props} />
  : <Page><Strip design="Negative">{say('count_insecure')}</Strip></Page>;

/** A paper from the computer: a photo or a PDF. */
export function PickFile({ children, onPick }: { children: ReactNode; onPick: (file: File) => void }) {
  const pick = (files: FileList | null) => { if (files?.[0]) onPick(files[0]); };
  return (
    <FileUploader hideInput accept="image/jpeg,image/png,application/pdf" onChange={e => pick(e.detail.files)}>
      <Button>{children}</Button>
    </FileUploader>
  );
}

const unsent = ({ waiting, photos }: Queue) => joined([waiting && `${waiting} รายการ`, photos && `${photos} รูป`], ' กับ ');
const WAITS: Record<string, [state: string, next: string]> = {
  offline: ['ไม่มีสัญญาณ', 'จะส่งเองเมื่อมีสัญญาณ'],
  login_needed: ['หมดเวลาล็อกอิน', 'จะส่งเองเมื่อล็อกอินใหม่'],
};
/** Tells the counter what still lies on the phone. Nothing on the phone, nothing on the screen. */
export function QueueStrip({ user, short }: { user: User; short?: boolean }) {
  const online = useOnline();
  const queue = useQueue(user);
  const { busy, run } = useAction();
  const what = queue && unsent(queue);
  if (!what) return null;
  const [state, next] = WAITS[online ? queue.problem : 'offline'] ?? [];
  if (short) return <p className="count-queued">{state ? `${state} เก็บไว้ในโทรศัพท์ ${what}` : `กำลังส่ง ${what}`}</p>;
  return (
    <div className="count-queue">
      <Strip design={state ? 'Critical' : 'Information'}>
        {state ? `${state} เก็บไว้ในโทรศัพท์ ${what} ${next}` : `ยังไม่ได้ส่ง ${what}`}
      </Strip>
      <Button design="Transparent" disabled={busy} onClick={() => run(() => send(user))}>
        {busy ? 'กำลังส่ง' : 'ส่งตอนนี้'}
      </Button>
    </div>
  );
}
/** Lines of whoever used this phone before. Only he can send them, so he has to be found. */
export function OthersStrip({ user }: { user: User }) {
  const others = useQueue(user)?.others ?? [];
  return others.length > 0 && <Strip design="Critical">
    โทรศัพท์นี้ยังเก็บ {others.length} รายการของ{joined([...new Set(others)], ', ')} ที่ยังไม่ได้ส่ง
    {' '}ให้เจ้าของล็อกอินที่เครื่องนี้ แล้วระบบจะส่งให้
  </Strip>;
}
/** Stands beside the logout button: what this user would leave behind on the phone. */
export function LeftBehind({ user }: { user: User }) {
  const queue = useQueue(user);
  const what = queue && unsent(queue);
  if (!what) return null;
  return <Strip design="Critical">ยังไม่ได้ส่ง {what} ถ้าออกจากระบบตอนนี้ จะค้างจนกว่าคุณจะล็อกอินที่เครื่องนี้อีกครั้ง</Strip>;
}
