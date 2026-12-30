// The few building blocks every page uses, so that waiting, empty and error look the same everywhere.
import { Bar, BusyIndicator, Button, IllustratedMessage, Label, MessageStrip, Text, Title } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-fiori/dist/illustrations/NoData.js';
import '@ui5/webcomponents-icons/dist/nav-back.js';
import { useCallback, useEffect, useRef, useState, type ReactNode } from 'react';
import { ApiError, messageOf } from './api.ts';
import { go } from './router.ts';

/** Loads data for a page and can load it again. The old data stays on the screen while the new is on its way. */
export function useLoad<T>(load: () => Promise<T>, deps: unknown[] = []) {
  const [state, set] = useState<{ data?: T; error?: string; busy: boolean }>({ busy: true });
  const asked = useRef(0);
  const again = useCallback(async () => {
    const mine = ++asked.current;                     // a slow answer to an older question must not cover the newer one
    set(s => s.data ? { ...s, busy: true } : { busy: true });
    const answer = await load().then(data => ({ data }), e => ({ error: messageOf(e) }));
    if (mine === asked.current) set(s => ({ data: s.data, ...answer, busy: false }));
  }, deps);
  useEffect(() => {
    again();
    addEventListener('ams-back', again);              // logged on again: what had failed comes now, what was typed is still there
    return () => removeEventListener('ams-back', again);
  }, [again]);
  const put = (data: T) => { asked.current++; set({ data, busy: false }); };
  return { ...state, again, put };
}
/** Runs one action at a time and keeps the message when it fails. */
export function useAction() {
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState('');
  const fail = (e: unknown) => {
    setError(messageOf(e));
    // somebody waits for this: when a dialog covers the bar, the login comes by itself (LoginAgain)
    if (e instanceof ApiError && e.code === 'login_needed') dispatchEvent(new Event('ams-ask'));
  };
  const run = async (action: () => Promise<unknown>) => {
    if (busy) return false;
    setBusy(true); setError('');
    try { await action(); return true; } catch (e) { fail(e); return false; }
    finally { setBusy(false); }
  };
  return { busy, error, run, clear: () => setError('') };
}

/** One page: its body, the messages at the top and the buttons at the bottom. */
export function Page({ children, error, wide, footer, busy }: {
  children: ReactNode; error?: string; wide?: boolean; footer?: ReactNode; busy?: boolean;
}) {
  useEffect(() => { if (error) scrollTo(0, 0); }, [error]);              // the button may be far below the message
  return (
    <div className={wide ? 'page wide' : 'page'}>
      <main aria-busy={busy}>
        {error && <Strip design="Negative">{error}</Strip>}
        {children}
      </main>
      {footer && <footer><Bar design="FloatingFooter" endContent={<>{footer}</>} /></footer>}
    </div>
  );
}
interface StripProps { design?: 'Information' | 'Positive' | 'Critical' | 'Negative'; children: ReactNode }
/** A message that takes several lines. UI5 sets them so close that Thai vowels touch the line above. */
export const Strip = ({ design = 'Information', children }: StripProps) =>
  <MessageStrip design={design} hideCloseButton>
    <span className="strip-lines" role={design === 'Negative' ? 'alert' : undefined}>{children}</span>
  </MessageStrip>;
/** Stands in the place of data that is not there yet. When it did not come, it says why and offers to try again. */
export const Waiting = ({ error, again }: { error?: string; again?: () => void }) => error
  ? <><Strip design="Negative">{error}</Strip><Button onClick={again}>ลองใหม่</Button></>
  : <div className="center"><BusyIndicator active size="L" text="กำลังโหลด" /></div>;
export const Empty = ({ title, hint }: { title: string; hint?: string }) =>
  <IllustratedMessage name="NoData" design="Auto" titleText={title} subtitleText={hint ?? ''} />;

type Rows = [label: string, value: ReactNode | undefined][];
/** A card with a title and lines of label and value. An empty value shows a dash, a missing one is left out. */
export function Card({ title, rows = [], children }: { title?: string; rows?: Rows; children?: ReactNode }) {
  const shown = rows.filter(([, value]) => value !== undefined);
  return (
    <section className="card">
      {title && <Title>{title}</Title>}
      {shown.length > 0 && <dl>{shown.map(([label, value]) => (
        <div key={label}>
          <dt><Label>{label}</Label></dt>
          <dd>{typeof value === 'object' && value !== null ? value : <Text>{String(value || '-')}</Text>}</dd>
        </div>
      ))}</dl>}
      {children}
    </section>
  );
}
/** Stands on the left of the bar at the bottom, away from the button that does something. */
export const Back = ({ to }: { to: string }) =>
  <Button slot="startContent" design="Transparent" icon="nav-back" onClick={() => go(to)}>กลับ</Button>;

// ---------- how things are written on the screen
/** Zeros in front are cut for the eye only. */
export const short = (n: string | null | undefined) => (n ?? '').replace(/^0+(?=.)/, '');
export const assetNo = (a: { assetNo: string; subNo: string }) => `${short(a.assetNo)}-${short(a.subNo)}`;
/** 2027-02-15 is a day already. A time comes as UTC: after 17:00 it is the next day in Thailand. */
export const day = (iso: string | null | undefined) =>
  iso && iso.length > 10 ? time(iso).slice(0, 10) : (iso ?? '').split('-').reverse().join('.');
export const time = (iso: string | null | undefined) => iso ? new Intl.DateTimeFormat('en-GB', {
  timeZone: 'Asia/Bangkok', day: '2-digit', month: '2-digit', year: 'numeric', hour: '2-digit', minute: '2-digit',
}).format(new Date(iso)).replace(',', '').replaceAll('/', '.') : '';
export const money = (v: string | null | undefined) =>
  v == null ? '' : new Intl.NumberFormat('en-US', { minimumFractionDigits: 2 }).format(Number(v));
export const place = (p: { location?: string | null; room?: string | null }) =>
  [p.location, p.room].filter(Boolean).join(' / ') || '-';
const TONES = [
  ['Positive', ['พร้อมใช้', 'ส่งแล้ว', 'เสร็จ', 'ตรง', 'ปิดแล้ว', 'มีมูลค่าแล้ว', 'เผยแพร่แล้ว', 'ใช้อยู่']],
  ['Negative', ['SAP ไม่รับ', 'หาไม่เจอ', 'ไม่อนุมัติ', 'ยอดไม่ตรง']],
  ['Critical', ['รอส่ง', 'รออนุมัติ', 'รอบัญชี', 'ผิดที่', 'นอกทะเบียน', 'รอดูของ', 'รอตัดสิน', 'รอตัดออก',
    'ยังไม่ส่งมอบ', 'ตามของ', 'รอเผยแพร่', 'ใหม่ รอเปิดใช้']],
  ['Information', ['กำลังนับ', 'เตรียม', 'ร่าง', 'ส่งซ่อม', 'ให้ยืม', 'รออ่าน']],
  ['None', ['ตัดออกแล้ว', 'ยกเลิก', 'ปิดไม่ให้เลือก', 'ยังไม่นับ', 'รอปิดรอบ', 'ไม่ส่ง']],
] as const;
/** Only the words above: when a page shows another one, npm run typecheck stops there. */
export type Status = typeof TONES[number][1][number];
/** The colour of a status, the same on every page. A word this page does not know yet is orange. */
export const tone = (status: Status) =>
  TONES.find(([, all]) => (all as readonly string[]).includes(status))?.[0] ?? 'Critical';
