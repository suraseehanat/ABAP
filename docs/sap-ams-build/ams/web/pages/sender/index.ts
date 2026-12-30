import '@ui5/webcomponents-icons/dist/compare.js';
import '@ui5/webcomponents-icons/dist/paper-plane.js';
import type { Role } from '../../../shared/types.ts';
import type { PageDef } from '../../pages.ts';
import { ConflictsPage } from './ConflictsPage.tsx';
import { MessagePage } from './MessagePage.tsx';
import { OutboxPage } from './OutboxPage.tsx';
import './sender.css';

const READERS: Role[] = ['ผู้ดูแลระบบ AMS', 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'];
export const pages: PageDef[] = [
  { path: '/sap/outbox', title: 'รายการส่ง SAP', el: OutboxPage, who: READERS, menu: { group: 'SAP', icon: 'paper-plane' } },
  { path: '/sap/outbox/:id', title: 'รายการส่ง SAP', el: MessagePage, who: READERS },
  { path: '/conflicts', title: 'ข้อมูลที่ไม่ตรงกับ SAP', el: ConflictsPage, menu: { group: 'งานประจำวัน', icon: 'compare' },
    who: ['ผู้ดูแลพื้นที่', 'หัวหน้าแผนก', 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'] },
];
