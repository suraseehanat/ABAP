// What does not agree with SAP: the keeper goes and looks, then he decides. Who holds a thing is decided by the head.
import type { Role } from '../../shared/types.ts';
import { decide, see } from '../conflict-steps.ts';
import { conflictCases } from '../conflict-view.ts';
import { need, type Ctx, type Route } from '../http.ts';

const id = (c: Ctx) => /^\d{1,15}$/.test(c.params.id) ? Number(c.params.id) : 0;       // 0 is never a number of a conflict
const WHO: Role[] = ['ผู้ดูแลพื้นที่', 'หัวหน้าแผนก'];

async function decideOne(c: Ctx) {
  need(['AMS ถูก', 'SAP ถูก'].includes(c.body.decision), 400, 'conflict_not_seen');
  await decide(c.db, c.user, id(c), c.body.decision === 'AMS ถูก' ? 'AMS' : 'SAP');
}
export const routes: Route[] = [
  { method: 'GET', path: '/api/conflicts', who: [...WHO, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'], run: c => conflictCases(c.db, c.user) },
  { method: 'POST', path: '/api/conflicts/:id/see', who: WHO, run: c => see(c.db, c.user, id(c), c.body) },
  { method: 'POST', path: '/api/conflicts/:id/decide', who: WHO, run: decideOne },
];
