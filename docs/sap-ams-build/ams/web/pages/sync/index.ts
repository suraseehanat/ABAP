import '@ui5/webcomponents-icons/dist/history.js';
import '@ui5/webcomponents-icons/dist/map.js';
import '@ui5/webcomponents-icons/dist/money-bills.js';
import '@ui5/webcomponents-icons/dist/synchronize.js';
import type { PageDef } from '../../pages.ts';
import { CodesPage } from './CodesPage.tsx';
import { EventsPage } from './EventsPage.tsx';
import { SyncPage } from './SyncPage.tsx';
import { ValuesPage } from './ValuesPage.tsx';

export const pages: PageDef[] = [
  { path: '/sap/sync', title: 'ผลการอ่านจาก SAP', el: SyncPage, menu: { group: 'SAP', icon: 'synchronize' },
    who: ['ผู้ดูแลระบบ AMS', 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'] },
  { path: '/sap/events', title: 'สิ่งที่เปลี่ยนใน SAP', el: EventsPage, menu: { group: 'SAP', icon: 'history' },
    who: ['ผู้ดูแลระบบ AMS', 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'] },
  { path: '/sap/values', title: 'อ่านมูลค่าจาก SAP', el: ValuesPage, menu: { group: 'SAP', icon: 'money-bills' },
    who: ['บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'] },
  { path: '/codes', title: 'รหัสที่ตั้งและห้อง', el: CodesPage, menu: { group: 'ตั้งค่า', icon: 'map' },
    who: ['ผู้ดูแลระบบ AMS', 'ผู้ตรวจสอบ'] },
];
