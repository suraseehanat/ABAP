import { useEffect, useState } from 'react';
import { tagFromScan } from '../shared/tag.ts';
import type { User } from '../shared/types.ts';
import { Boundary } from './Boundary.tsx';
import { Login, LoginAgain } from './Login.tsx';
import { logout, whoAmI } from './offline/session.ts';
import { mayOpen, PAGES } from './pages.ts';
import { go, match, usePath } from './router.ts';
import { Shell } from './Shell.tsx';
import { Empty, Page, Waiting } from './ui.tsx';

export function App() {
  const [user, setUser] = useState<User | null | undefined>();         // undefined = not known yet
  const [expired, setExpired] = useState(false);
  const url = usePath();
  const [path, query = ''] = url.split('?');

  const enter = (u: User) => {
    setUser(u);
    setExpired(false);
    dispatchEvent(new Event('ams-back'));             // the open page asks again for what it did not get
  };
  useEffect(() => {
    const look = () => { whoAmI().then(enter, () => setUser(null)); };
    const ended = () => setExpired(true);
    look();
    addEventListener('ams-login', ended);
    addEventListener('storage', look);                // somebody logged on or off in another tab: they share one cookie
    return () => { removeEventListener('ams-login', ended); removeEventListener('storage', look); };
  }, []);
  useEffect(() => {                                   // a label read with the phone's own camera opens /TC-MC-0012
    const tag = user && tagFromScan(path);
    if (tag) go(`/scan?tag=${tag}`, true);
  }, [user, path]);

  if (user === undefined) return <Waiting />;
  if (!user) return <Login onLogin={enter} />;

  const page = PAGES.find(p => match(p.path, path));
  const El = page?.el;
  // whoever logs on next starts on the first page, not on the last page of somebody else
  const leave = () => logout().then(() => { go('/', true); setUser(null); });
  return (
    <Shell user={user} title={page?.title ?? 'AMS'} path={path} onLogout={leave}>
      <LoginAgain needed={expired} onLogin={enter} />
      {!El ? <Page><Empty title="ไม่มีหน้านี้" hint="ที่อยู่เว็บอาจพิมพ์ผิด หรือหน้านี้ถูกย้าย" /></Page>
        : !mayOpen(page!, user)
          ? <Page><Empty title="บทบาทของคุณเปิดหน้านี้ไม่ได้" hint="ถ้าต้องใช้ แจ้งผู้ดูแลระบบ AMS" /></Page>
          : <Boundary key={user.userId + path}>
            <El user={user} params={match(page!.path, path)!} query={new URLSearchParams(query)} />
          </Boundary>}
    </Shell>
  );
}
