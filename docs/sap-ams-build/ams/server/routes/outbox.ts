// The queue to SAP for the administrator. Accounting and
// the auditor see the same pages and cannot press anything.
import { isDay } from '../../shared/day.ts';
import type { Role } from '../../shared/types.ts';
import { addFreeze, listFreezes, releaseFreeze } from '../freezes.ts';
import type { Ctx, Route } from '../http.ts';
import { cancelMessage, sendAgain, sendAnew } from '../outbox-steps.ts';
import { inSap, outboxMessage, outboxPage } from '../outbox-view.ts';

const ADMIN: Role[] = ['ผู้ดูแลระบบ AMS'], READERS: Role[] = [...ADMIN, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ'];
// 0 is never the number of a message
const id = (c: Ctx) => /^\d{1,15}$/.test(c.params.id) ? Number(c.params.id) : 0;
const day = (v: string | null) => isDay(v) ? v : null;

const list = ({ db, query }: Ctx) => outboxPage(db, {
  status: query.get('status') || null, from: day(query.get('from')), to: day(query.get('to')),
  page: Math.max(1, Math.trunc(Number(query.get('page'))) || 1),
});
/** With effectiveOn or newNumber a new message is made, and the page goes on to that one. */
async function retry(c: Ctx) {
  if (c.body.effectiveOn) return { messageId: await sendAnew(c.db, c.user, id(c), String(c.body.effectiveOn)) };
  if (c.body.newNumber === true) return { messageId: await sendAnew(c.db, c.user, id(c)) };
  await sendAgain(c.db, c.user, id(c));
  return { messageId: id(c) };
}
export const routes: Route[] = [
  { method: 'GET', path: '/api/outbox', who: READERS, run: list },
  { method: 'GET', path: '/api/outbox/:id', who: READERS, run: c => outboxMessage(c.db, c.user, id(c)) },
  { method: 'GET', path: '/api/outbox/:id/sap', who: READERS, run: c => inSap(c.db, id(c)) },
  { method: 'POST', path: '/api/outbox/:id/retry', who: ADMIN, run: retry },
  { method: 'POST', path: '/api/outbox/:id/cancel', who: ADMIN,
    run: c => cancelMessage(c.db, c.user, id(c), String(c.body.reason ?? '').trim()) },
  { method: 'GET', path: '/api/freezes', who: READERS, run: c => listFreezes(c.db) },
  { method: 'POST', path: '/api/freezes', who: ADMIN, run: c => addFreeze(c.db, String(c.body.reason), c.body.startsAt ?? null) },
  { method: 'POST', path: '/api/freezes/:id/release', who: ADMIN,
    run: c => releaseFreeze(c.db, c.user, id(c), c.body.closedYear) },
];
