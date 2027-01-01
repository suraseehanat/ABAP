import '@ui5/webcomponents-icons/dist/search.js';
import type { PageDef } from '../../pages.ts';
import { ItemPage } from './ItemPage.tsx';
import { ListPage } from './ListPage.tsx';
import { TodoPage } from './TodoPage.tsx';

export const pages: PageDef[] = [
  { path: '/', title: 'งานของฉัน', el: TodoPage, menu: { group: 'งานประจำวัน', icon: 'home' } },
  { path: '/items', title: 'ค้นหาและรายการ', el: ListPage, menu: { group: 'งานประจำวัน', icon: 'search' } },
  { path: '/items/:id', title: 'หน้าเครื่อง', el: ItemPage },
];
