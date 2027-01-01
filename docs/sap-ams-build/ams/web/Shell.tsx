import { Button, List, ListItemGroup, ListItemStandard, Popover } from '@ui5/webcomponents-react';
import '@ui5/webcomponents-icons/dist/bar-code.js';
import '@ui5/webcomponents-icons/dist/home.js';
import '@ui5/webcomponents-icons/dist/log.js';
import '@ui5/webcomponents-icons/dist/menu2.js';
import '@ui5/webcomponents-icons/dist/person-placeholder.js';
import { useEffect, useRef, useState, type ReactNode } from 'react';
import type { User, UserRole } from '../shared/types.ts';
import { GROUPS, mayOpen, PAGES } from './pages.ts';
import { LeftBehind } from './pages/count/parts.tsx';
import { go } from './router.ts';

/** ผู้ดูแลพื้นที่ WELD, หัวหน้าแผนก 1010 */
const roleName = ({ role, location, cost_center }: UserRole) =>
  [role, location ?? cost_center?.replace(/^0+/, '')].filter(Boolean).join(' ');

/** The bar at the top and the menu. On a phone the two things done most, home and scan, stay one tap away. */
export function Shell({ user, title, path, children, onLogout }: {
  user: User; title: string; path: string; children: ReactNode; onLogout: () => void;
}) {
  const [menu, setMenu] = useState(false);
  const [me, setMe] = useState(false);
  const entries = PAGES.filter(p => p.menu && mayOpen(p, user));
  const groups = GROUPS.filter(g => entries.some(p => p.menu!.group === g));
  const heading = useRef<HTMLHeadingElement>(null), before = useRef(path);
  useEffect(() => {                                   // a screen reader says the new title and goes on reading from there
    document.title = `${title} · AMS`;
    if (path !== before.current) heading.current!.focus({ preventScroll: true });
    before.current = path;
  }, [title, path]);
  return (
    <>
      <header className="shell">
        <Button id="menu" design="Transparent" icon="menu2" tooltip="เมนู" onClick={() => setMenu(true)} />
        <h1 ref={heading} tabIndex={-1}>{title}</h1>
        {path !== '/' && <Button design="Transparent" icon="home" tooltip="งานของฉัน" onClick={() => go('/')} />}
        <Button design="Transparent" icon="bar-code" tooltip="สแกนป้าย" onClick={() => go('/scan')} />
        <Button id="me" design="Transparent" icon="person-placeholder" tooltip={user.name} onClick={() => setMe(true)} />
      </header>
      <Popover opener="menu" open={menu} onClose={() => setMenu(false)} placement="Bottom" horizontalAlign="Start" hideArrow>
        <List onItemClick={e => { setMenu(false); go((e.detail.item as HTMLElement).dataset.path!); }}>
          {groups.map(g => (
            <ListItemGroup key={g} headerText={g}>
              {entries.filter(p => p.menu!.group === g).map(p =>
                <ListItemStandard key={p.path} icon={p.menu!.icon} data-path={p.path} text={p.title} />)}
            </ListItemGroup>
          ))}
        </List>
      </Popover>
      <Popover opener="me" open={me} onClose={() => setMe(false)} placement="Bottom" headerText={user.name}>
        <p className="roles">{[...new Set(user.roles.map(roleName))].join(', ')}</p>
        {me && <LeftBehind user={user} />}
        <Button design="Transparent" icon="log" onClick={onLogout}>ออกจากระบบ</Button>
      </Popover>
      {children}
    </>
  );
}
