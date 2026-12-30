import type { AskItem, Asking, Person, Role } from '../../shared/types.ts';
import { AppError, type Ctx, type Route } from '../http.ts';
import { toItem } from '../items.ts';
import { ASKINGS, askRows, everybody, obstacle, type Row } from '../request-rules.ts';
import { listRequests, readRequest } from '../request-view.ts';
import { approve, cancel, confirm, createRequest, postRetirement, reject } from '../requests.ts';

const text = (v: unknown) => typeof v === 'string' ? v.trim() : '';
const orNull = (v: unknown) => text(v) || null;

/** Every step answers with the request as it looks now, so the page never shows an old status. */
async function answer(c: Ctx, no = c.params.no) {
  const request = await readRequest(c.db, c.user, no);
  if (!request) throw new AppError(404, 'request_unknown');     // the same words for a wrong number and for a stranger
  return request;
}

/** Items to ask for. A tag or an item number gives that item with the parts fixed to it, other text what the user looks after. */
async function find(c: Ctx): Promise<AskItem[]> {
  const q = text(c.query.get('q'));
  if (!q) return [];
  const exact = await askRows(c.db,
    '$1 in (i.item_id, i.tag_no) or i.parent_item_id in (select item_id from ams_item where $1 in (item_id, tag_no))', [q]);
  const rows = exact.length ? exact : await askRows(c.db,
    `i.status <> 'ตัดออกแล้ว' and strpos(lower(concat_ws(' ', i.name, i.tag_no, i.serial_no, l.asset_no)), lower($1)) > 0`, [q]);
  const found = rows.map(r => asked(c, r));
  if (exact.length) return found;                     // also when it belongs to somebody else: the page says to whom to go
  return found.filter(f => ASKINGS.some(type => f.obstacles[type] !== 'request_item_not_yours')).slice(0, 20);
}
const asked = (c: Ctx, r: Row): AskItem => ({
  item: toItem(r, c.user), openRequest: r.open_request,
  at: { plant: r.plant, location: r.location, room: r.room, holderNo: r.holder_no },
  obstacles: Object.fromEntries(ASKINGS.map(type => [type, obstacle(c.user, type, r)])),
});

/** People who can hold something: they have an employee number and a login, because the new holder confirms in person. */
async function people(c: Ctx): Promise<Person[]> {
  const q = text(c.query.get('q')).toLowerCase();
  const known = (await everybody(c.db)).filter(p => p.active && p.employeeNo);
  return known.filter(p => `${p.name} ${p.employeeNo}`.toLowerCase().includes(q))
    .slice(0, 20).map(p => ({ employeeNo: p.employeeNo!, name: p.name }));
}

const ASKERS: Role[] = ['ผู้ถือครอง', 'ผู้ดูแลพื้นที่'];
/** One step of a request: the function does the work and checks the rights, the page gets the new state. */
const step = (name: string, who: Route['who'], act: (c: Ctx) => Promise<unknown>): Route =>
  ({ method: 'POST', path: `/api/requests/:no/${name}`, who, run: async c => { await act(c); return answer(c); } });

export const routes: Route[] = [
  { method: 'GET', path: '/api/request-items', who: ASKERS, run: find },
  { method: 'GET', path: '/api/people', who: ASKERS, run: people },
  { method: 'GET', path: '/api/requests', who: 'login', run: c => listRequests(c.db, c.user, text(c.query.get('box'))) },
  { method: 'GET', path: '/api/requests/:no', who: 'login', run: c => answer(c) },
  { method: 'POST', path: '/api/requests', who: ASKERS, run: async c => answer(c, await createRequest(c.db, c.user, {
    type: text(c.body.type) as Asking, reason: text(c.body.reason), plannedOn: c.body.plannedOn,
    itemIds: Array.isArray(c.body.itemIds) ? c.body.itemIds.map(String) : [],
    to: { plant: text(c.body.to?.plant) || undefined, location: orNull(c.body.to?.location),
      room: orNull(c.body.to?.room), holderNo: orNull(c.body.to?.holderNo) },
  })) },
  step('approve', ['หัวหน้าแผนก'], c => approve(c.db, c.user, c.params.no)),
  step('reject', ['หัวหน้าแผนก'], c => reject(c.db, c.user, c.params.no, text(c.body.reason))),
  step('cancel', 'login', c => cancel(c.db, c.user, c.params.no)),
  step('confirm', 'login', c => confirm(c.db, c.user, c.params.no, c.body.movedOn, c.body.late === true)),
  step('post', ['บัญชีสินทรัพย์'], c => postRetirement(c.db, c.user, c.params.no, {
    sapDocNo: orNull(c.body.sapDocNo), fiscalYear: Number(c.body.fiscalYear), effectiveOn: c.body.effectiveOn,
  })),
];
