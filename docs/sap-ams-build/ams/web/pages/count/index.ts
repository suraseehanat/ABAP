import type { Role } from '../../../shared/types.ts';
import type { PageDef } from '../../pages.ts';
import { AreaPage } from './AreaPage.tsx';
import './count.css';
import { CountPage } from './CountPage.tsx';
import { onlyHttps } from './parts.tsx';
import { RoundPage } from './RoundPage.tsx';
import { RoundsPage } from './RoundsPage.tsx';
import '@ui5/webcomponents-icons/dist/checklist-item.js';
import '@ui5/webcomponents-icons/dist/survey.js';

const READERS: Role[] = ['บัญชีสินทรัพย์', 'หัวหน้าแผนก', 'ผู้ดูแลพื้นที่', 'ผู้ตรวจสอบ'];

export const pages: PageDef[] = [
  {
    path: '/count', title: 'ตรวจนับ', el: onlyHttps(CountPage),
    menu: { group: 'ตรวจนับ', icon: 'checklist-item' },
  },
  { path: '/count/:no/:location', title: 'ตรวจนับ', el: onlyHttps(AreaPage) },
  { path: '/rounds', title: 'สรุปรอบนับ', el: RoundsPage, who: READERS, menu: { group: 'ตรวจนับ', icon: 'survey' } },
  { path: '/rounds/:no', title: 'สรุปรอบนับ', el: RoundPage, who: READERS },
];
