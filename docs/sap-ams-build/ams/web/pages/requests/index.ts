import '@ui5/webcomponents-icons/dist/approvals.js';
import '@ui5/webcomponents-icons/dist/request.js';
import '@ui5/webcomponents-icons/dist/shipping-status.js';
import type { Role } from '../../../shared/types.ts';
import type { PageDef } from '../../pages.ts';
import { ApprovalsPage } from './ApprovalsPage.tsx';
import { DetailPage } from './DetailPage.tsx';
import { ListPage } from './ListPage.tsx';
import { NewPage } from './NewPage.tsx';
import { ReceiptsPage } from './ReceiptsPage.tsx';
import './requests.css';

const ASKERS: Role[] = ['ผู้ถือครอง', 'ผู้ดูแลพื้นที่'];
export const pages: PageDef[] = [
  { path: '/requests', title: 'คำขอ', el: ListPage, menu: { group: 'งานประจำวัน', icon: 'request' } },
  { path: '/requests/new', title: 'เปิดคำขอ', el: NewPage, who: ASKERS },          // before :no, the first match wins
  { path: '/requests/:no', title: 'คำขอ', el: DetailPage },
  { path: '/approvals', title: 'อนุมัติคำขอ', el: ApprovalsPage, who: ['หัวหน้าแผนก'],
    menu: { group: 'งานประจำวัน', icon: 'approvals' } },
  { path: '/receipts', title: 'รับมอบของ', el: ReceiptsPage, who: ASKERS,
    menu: { group: 'งานประจำวัน', icon: 'shipping-status' } },
];
