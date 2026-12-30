// The doors to the requests. Who may do what in detail is decided in request-rules.ts.
import type { AskItem, Asking, AssetKey, Person, Role } from '../../shared/types.ts';
import { AppError, type Ctx, type Route } from '../http.ts';
import { maySee, toItem } from '../items.ts';
import { readOne } from '../jobs/sync.ts';
import { ASKINGS, askRows, everybody, obstacle, type Row } from '../request-rules.ts';
import { listRequests, readRequest } from '../request-view.ts';
import { approve, cancel, confirm, createRequest, postRetirement, reject } from '../requests.ts';

const text = (v: unknown) => typeof v === 'string' ? v.trim() : '';
const orNull = (v: unknown) => text(v) || null;

/** Every step answers with the request as it looks now, so the page never shows an old status. */
async function answer(c: Ctx, no = c.params.no) {
  const request = await readRequest(c.db, c.user, no);
  // the same words for a wrong number and for a stranger
  if (!request) throw new AppError(404, 'request_unknown');
  return request;
}

/** Items to ask for. A tag or an item number gives that item with
 *  the parts fixed to it, other text what the user looks after. */
async function find(c: Ctx): Promise<AskItem[]> {
  const q = text(c.query.get('q'));
  if (!q) return [];
  const exact = await askRows(c.db,
    '$1 in (i.item_id, i.tag_no) or i.parent_item_id in (select item_id from ams_item where $1 in (item_id, tag_no))', [q]);
  const rows = exact.length ? exact : await askRows(c.db,
    `i.status <> 'ตัดออกแล้ว' and strpos(lower(concat_ws(' ', i.name, i.tag_no, i.serial_no, l.asset_no)), lower($1)) > 0`, [q]);
  const found = rows.map(r => asked(c, r));
  // also when it belongs to somebody else: the page says to whom to go
  if (exact.length) return found;
  return found.filter(f => ASKINGS.some(type => f.obstacles[type] !== 'request_item_not_yours')).slice(0, 20);
}
/** A stranger learns whom to ask, as on the page of the item, but not who holds the thing and in which room. */
function asked(c: Ctx, r: Row): AskItem {
  const all = maySee(r, c.user);
  return {
    item: toItem(r, c.user), openRequest: all ? r.open_request : null,
    at: { plant: r.plant, location: r.location, room: all ? r.room : null, holderNo: all ? r.holder_no : null },
    obstacles: Object.fromEntries(ASKINGS.map(type => [type, obstacle(c.user, type, r)])),
  };
}

/** People who can hold something: they have an employee number
 *  and a login, because the new holder confirms in person. */
async function people(c: Ctx): Promise<Person[]> {
  const q = text(c.query.get('q')).toLowerCase();
  const known = (await everybody(c.db)).filter(p => p.active && p.employeeNo);
  return known.filter(p => `${p.name} ${p.employeeNo}`.toLowerCase().includes(q))
    .slice(0, 20).map(p => ({ employeeNo: p.employeeNo!, name: p.name }));
}

async function ask(c: Ctx) {
  const { type, reason, plannedOn, itemIds, to } = c.body;
  const no = await createRequest(c.db, c.user, {
    type: text(type) as Asking, reason: text(reason), plannedOn, itemIds: Array.isArray(itemIds) ? itemIds.map(String) : [],
    to: {
      plant: text(to?.plant) || undefined, location: orNull(to?.location),
      holderNo: orNull(to?.holderNo),
      // no word about the room is not the same as no room
      room: to?.room === undefined ? undefined : orNull(to.room),
    },
  });
  if (type === 'ตัดออก') readAgain(c, no).catch(console.error);
  return answer(c, no);
}
/** The head decides on costs and quantity, and the copy can be a day old. Nobody waits
 *  for it here: without an answer the page shows the time of the copy as before. */
async function readAgain({ db }: Ctx, no: string) {
  const numbers = await db.q<AssetKey>(
    `select distinct company_code as "companyCode", asset_no as "assetNo", sub_no as "subNo"
     from ams_sap_link join ams_request_item using (item_id) where request_no = $1 and valid_to is null`, [no]);
  for (const number of numbers) await readOne(db, number).catch(() => { });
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
  { method: 'POST', path: '/api/requests', who: ASKERS, run: ask },
  step('approve', ['หัวหน้าแผนก'], c => approve(c.db, c.user, c.params.no)),
  step('reject', ['หัวหน้าแผนก'], c => reject(c.db, c.user, c.params.no, text(c.body.reason))),
  step('cancel', 'login', c => cancel(c.db, c.user, c.params.no)),
  step('confirm', 'login', c => confirm(c.db, c.user, c.params.no, c.body.movedOn, c.body.late === true)),
  step('post', ['บัญชีสินทรัพย์'], c => postRetirement(c.db, c.user, c.params.no, {
    sapDocNo: orNull(c.body.sapDocNo), fiscalYear: Number(c.body.fiscalYear), effectiveOn: c.body.effectiveOn,
  })),
];
