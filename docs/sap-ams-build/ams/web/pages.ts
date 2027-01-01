// Every module registers its pages here. A page says who may open it, and whether it stands in the menu.
import type { ComponentType } from 'react';
import type { Role, User } from '../shared/types.ts';

/** The groups of the menu, what people do every day first. */
export const GROUPS = ['งานประจำวัน', 'ตรวจนับ', 'SAP', 'ตั้งค่า'] as const;
export interface PageProps { user: User; params: Record<string, string>; query: URLSearchParams }
export interface PageDef {
  path: string; title: string; el: ComponentType<PageProps>;
  who?: Role[];                                       // empty = everybody who is logged on
  menu?: { group: typeof GROUPS[number]; icon: string };
}
const found = import.meta.glob<{ pages: PageDef[] }>('./pages/*/index.ts', { eager: true });
export const PAGES: PageDef[] = Object.values(found).flatMap(m => m.pages);
export const mayOpen = (p: PageDef, u: User) => !p.who || u.roles.some(r => p.who!.includes(r.role));
