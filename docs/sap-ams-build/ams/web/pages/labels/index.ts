import '@ui5/webcomponents-icons/dist/bar-code.js';
import '@ui5/webcomponents-icons/dist/print.js';
import '@ui5/webcomponents-icons/dist/redo.js';
import type { PageDef } from '../../pages.ts';
import { PrintPage } from './PrintPage.tsx';
import { ReprintPage } from './ReprintPage.tsx';
import { ScanPage } from './ScanPage.tsx';

const group = 'งานประจำวัน';
export const pages: PageDef[] = [
  { path: '/scan', title: 'สแกนป้าย', el: ScanPage, menu: { group, icon: 'bar-code' } },
  { path: '/labels', title: 'พิมพ์ป้าย', el: PrintPage, menu: { group, icon: 'print' },
    who: ['ผู้ดูแลพื้นที่', 'บัญชีสินทรัพย์'] },
  { path: '/labels/reprint', title: 'พิมพ์ป้ายแทน', el: ReprintPage, menu: { group, icon: 'redo' },
    who: ['ผู้ดูแลพื้นที่'] },
];
