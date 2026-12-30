import { Link } from '@ui5/webcomponents-react';
import type { ReactNode } from 'react';
import { go } from '../../router.ts';

/** A real link, so it can be copied or opened in a new tab, but a plain click does not load the app again. */
export const GoLink = ({ to, children }: { to: string; children: ReactNode }) => (
  <Link href={to} wrappingType="Normal" onClick={e => {
    if (e.detail.ctrlKey || e.detail.metaKey) return;
    e.preventDefault();
    go(to);
  }}>{children}</Link>
);
