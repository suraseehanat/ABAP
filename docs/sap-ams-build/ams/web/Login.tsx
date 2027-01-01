import { Button, Dialog, Input, Label, Title } from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import { say } from '../shared/messages.ts';
import type { User } from '../shared/types.ts';
import { login } from './offline/session.ts';
import { lastUser } from './offline/store.ts';
import { Strip, useAction } from './ui.tsx';

type Props = { onLogin: (u: User) => void };
function Form({ onLogin }: Props) {
  const [userId, setUserId] = useState(lastUser()?.userId ?? '');        // whoever only ran out of time types the password
  const [password, setPassword] = useState('');
  const { busy, error, run } = useAction();
  const submit = () => run(async () => onLogin(await login(userId, password)));
  return (
    <form className="login" onSubmit={e => { e.preventDefault(); submit(); }}>
      {error && <Strip design="Negative">{error}</Strip>}
      <Label for="u" required>ชื่อผู้ใช้</Label>
      <Input id="u" value={userId} onInput={e => setUserId(e.target.value.trim())} />
      <Label for="p" required>รหัสผ่าน</Label>
      <Input id="p" type="Password" value={password} onInput={e => setPassword(e.target.value)} />
      <Button type="Submit" design="Emphasized" disabled={busy || !userId || !password}>
        {busy ? 'กำลังเข้าสู่ระบบ' : 'เข้าสู่ระบบ'}
      </Button>
    </form>
  );
}
export const Login = ({ onLogin }: Props) => (
  <div className="page"><main>
    <section className="card at-door">
      <Title level="H1" size="H3">AMS ไทยแคบิเนต</Title>
      {lastUser() && <Strip>{say('login_needed')}</Strip>}
      <Form onLogin={onLogin} />
    </section>
  </main></div>
);

/** The session has ended while somebody was working. The page stays with everything on it, and a counter in a hall without
 *  signal simply goes on. Nobody can reach the bar behind an open dialog. There the form comes by itself
 *  and on top, as soon as a button of the dialog needs the login. What was typed in the dialog stays. */
export function LoginAgain({ needed, onLogin }: Props & { needed: boolean }) {
  const [open, setOpen] = useState(false);
  useEffect(() => {
    const ask = () => { if (document.querySelector('ui5-dialog[open]')) setOpen(true); };
    addEventListener('ams-ask', ask);
    return () => removeEventListener('ams-ask', ask);
  }, []);
  useEffect(() => { if (!needed) setOpen(false); }, [needed]);
  if (!needed) return null;
  return (
    <div className="login-again">
      <Strip design="Critical">หมดเวลาล็อกอินแล้ว สิ่งที่กรอกหรือนับไว้ยังอยู่ ล็อกอินใหม่เมื่อมีสัญญาณ</Strip>
      <Button onClick={() => setOpen(true)}>ล็อกอิน</Button>
      <Dialog open={open} headerText={say('login_needed')} onClose={() => setOpen(false)}
        footer={<div className="ask-buttons"><Button onClick={() => setOpen(false)}>ไว้ทีหลัง</Button></div>}>
        <Form onLogin={onLogin} />
      </Dialog>
    </div>
  );
}
