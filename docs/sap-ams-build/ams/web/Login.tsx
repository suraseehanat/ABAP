import { Button, Input, Label, MessageStrip, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { User } from '../shared/types.ts';
import { api } from './api.ts';
import { useAction } from './ui.tsx';

export function Login({ onLogin }: { onLogin: (u: User) => void }) {
  const [userId, setUserId] = useState('');
  const [password, setPassword] = useState('');
  const { busy, error, run } = useAction();
  const submit = () => run(async () => { await api.post('/login', { userId, password }); onLogin(await api.get<User>('/me')); });
  return (
    <div className="page"><main>
      <form className="login card" onSubmit={e => { e.preventDefault(); submit(); }}>
        <Title level="H3">AMS ไทยแคบิเนต</Title>
        {error && <MessageStrip design="Negative" hideCloseButton>{error}</MessageStrip>}
        <Label for="u" required>ชื่อผู้ใช้</Label>
        <Input id="u" value={userId} onInput={e => setUserId(e.target.value.trim())} />
        <Label for="p" required>รหัสผ่าน</Label>
        <Input id="p" type="Password" value={password} onInput={e => setPassword(e.target.value)} />
        <Button type="Submit" design="Emphasized" disabled={busy || !userId || !password}>{busy ? 'กำลังเข้าสู่ระบบ' : 'เข้าสู่ระบบ'}</Button>
      </form>
    </main></div>
  );
}
