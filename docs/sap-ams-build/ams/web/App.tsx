import { useEffect, useState } from 'react';
import { tagFromScan } from '../shared/tag.ts';
import type { User } from '../shared/types.ts';
import { api } from './api.ts';
import { Login } from './Login.tsx';
import { forget, whoAmI } from './offline/session.ts';
import { mayOpen, PAGES } from './pages.ts';
import { go, match, usePath } from './router.ts';
import { Shell } from './Shell.tsx';
import { Empty, Page, Waiting } from './ui.tsx';

export function App() {
  const [user, setUser] = useState<User | null | undefined>();         // undefined = not known yet
  const url = usePath();
  const [path, query = ''] = url.split('?');

  useEffect(() => {
    whoAmI().then(setUser, () => setUser(null));
    const out = () => { forget(); setUser(null); };
    addEventListener('ams-login', out);
    return () => removeEventListener('ams-login', out);
  }, []);
  useEffect(() => {                                   // a label read with the phone's own camera opens /TC-MC-0012
    const tag = user && tagFromScan(path);
    if (tag) go(`/scan?tag=${tag}`, true);
  }, [user, path]);

  const logout = () => {
    forget();
    api.post('/logout').finally(() => setUser(null));
  };
  if (user === undefined) return <Waiting />;
  if (!user) return <Login onLogin={setUser} />;

  const page = PAGES.find(p => match(p.path, path));
  const El = page?.el;
  return (
    <Shell user={user} title={page?.title ?? 'AMS'} path={path} onLogout={logout}>
      {!El ? <Page><Empty title="ไม่มีหน้านี้" hint="ที่อยู่เว็บอาจพิมพ์ผิด หรือหน้านี้ถูกย้าย" /></Page>
        : !mayOpen(page!, user) ? <Page><Empty title="บทบาทของคุณเปิดหน้านี้ไม่ได้" hint="ถ้าต้องใช้ แจ้งผู้ดูแลระบบ AMS" /></Page>
          : <El key={path} user={user} params={match(page!.path, path)!} query={new URLSearchParams(query)} />}
    </Shell>
  );
}
