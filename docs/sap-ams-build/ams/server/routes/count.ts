// Counting: the phones of the counters, and the page of the round for accounting, heads and keepers.
import type { CountFollow, NewRound, Role, RoundSetup, RoundView, Spot } from '../../shared/types.ts';
import { has, looksAfter } from '../auth.ts';
import { addLineFile, addNote } from '../count-follow.ts';
import { countDates, countedThings } from '../count-lists.ts';
import { headsOf, mayFollow, maySign } from '../count-people.ts';
import { myCount, phoneList } from '../count-phone.ts';
import { roundList } from '../count-view.ts';
import {
  addLines, changeCounters, closeRound, deleteRound, finishArea, openRound, reportPhone, roundView,
  signArea, startRound,
} from '../count.ts';
import { need, type Ctx, type Route } from '../http.ts';

const READERS: Role[] = ['บัญชีสินทรัพย์', 'หัวหน้าแผนก', 'ผู้ดูแลพื้นที่', 'ผู้ตรวจสอบ'];
const ACCOUNTING: Role[] = ['บัญชีสินทรัพย์'];
const FOLLOWERS: Role[] = ['บัญชีสินทรัพย์', 'ผู้ดูแลพื้นที่'];
// lines in one request, a phone with more sends the rest afterwards
const MOST = 200;

/** Which places may this user look into? Accounting and the
 *  auditor into all of them, keepers and heads into their own. */
async function sightOf(c: Ctx): Promise<(...places: (Spot | null)[]) => boolean> {
  if (has(c.user, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ')) return () => true;
  const round = await c.db.one('select plant from ams_count_round where round_no = $1', [c.params.no]);
  const heads = await headsOf(c.db, c.params.no);
  return (...places) => places.some(p => p?.location && (
    looksAfter(c.user, { plant: round!.plant, location: p.location }) || maySign(c.user, heads.get(p.location)?.costCenter)));
}
/** Of a thing in another area people get the name and whom to ask, as everywhere in AMS. */
const nameOnly = (f: CountFollow): CountFollow => ({
  ...f, want: f.want && { ...f.want, room: null }, found: { ...f.found, room: null },
  serialNo: null, files: [],
  notes: f.notes.map(n => ({ ...n, note: 'มีบันทึกแล้ว ดูได้เฉพาะพื้นที่นั้น' })),
});
/** The round, with what this user may do in it. */
async function view(c: Ctx): Promise<RoundView> {
  const round = await roundView(c.db, c.params.no);
  const heads = await headsOf(c.db, c.params.no), sees = await sightOf(c);
  return {
    ...round,
    areas: round.areas.map(a => ({ ...a, maySign: maySign(c.user, heads.get(a.location)?.costCenter) })),
    follow: round.follow.map(f => {
      const mine = mayFollow(c.user, round.plant, f);
      const shown = mine || sees(f.want, f.found) ? f : nameOnly(f);
      const files = shown.files.map(x => ({ ...x, mine: x.by === c.user.userId }));
      return { ...shown, mine, files };
    }),
  };
}
async function things(c: Ctx) {
  const all = await countedThings(c.db, c.params.no), sees = await sightOf(c);
  return all.filter(t => sees(t.want, ...t.lines));
}
async function sapDates(c: Ctx) {
  const items = new Set((await things(c)).map(t => t.itemId));
  return (await countDates(c.db, c.params.no)).filter(d => items.has(d.itemId));
}

function open(c: Ctx) {
  const { plant, roundNo, areas }: NewRound = c.body;
  const complete = Array.isArray(areas) && areas.every(a => typeof a?.location === 'string' && Array.isArray(a.counters));
  need(typeof plant === 'string' && complete, 400, 'round_areas');
  return openRound(c.db, c.user, { plant, roundNo, areas }).then(no => ({ roundNo: no }));
}
function counters(c: Ctx) {
  const ids = c.body.counters;
  need(Array.isArray(ids) && ids.every(id => typeof id === 'string'), 422, 'area_no_counter');
  return changeCounters(c.db, c.user, c.params.no, c.params.location, ids);
}
/** What the form for a new round offers. */
async function setup(c: Ctx): Promise<RoundSetup> {
  const plant = c.query.get('plant') ?? '1000';
  return {
    plants: await c.db.q(`select plant, name from ams_ref_plant where status = 'ใช้อยู่' order by plant`),
    areas: await c.db.q(
      `select l.location, l.name, (select count(*) from ams_item i
                                   where (i.plant, i.location) = (l.plant, l.location) and i.status <> 'ตัดออกแล้ว') as items
       from ams_ref_location l where l.plant = $1 and l.status = 'ใช้อยู่' order by l.location`, [plant]),
    people: await c.db.q('select user_id as "userId", name from ams_user where active order by name'),
  };
}

function lines(c: Ctx) {
  need(Array.isArray(c.body.lines) && c.body.lines.length <= MOST, 400, 'line_bad');
  return addLines(c.db, c.user, c.params.no, c.body.lines);
}
async function upload(c: Ctx) {
  const kind = c.query.get('kind') ?? '';
  const mime = c.req.headers['content-type'] ?? '';
  const file = { kind, mime, key: c.query.get('key'), data: c.body };
  return { fileId: await addLineFile(c.db, c.user, c.params.line, file) };
}
const finish = (c: Ctx) => finishArea(c.db, c.user, c.params.no, c.params.location, c.body.phoneId);
const close = (c: Ctx) => closeRound(c.db, c.user, c.params.no, c.body.withoutPhones === true);
const erase = (c: Ctx) => deleteRound(c.db, c.user, c.params.no);
const sign = (c: Ctx) => signArea(c.db, c.user, c.params.no, c.params.location);

export const routes: Route[] = [
  // the phones; the functions check whether the user counts, keeps or holds
  { method: 'GET', path: '/api/count', who: 'login', run: c => myCount(c.db, c.user) },
  { method: 'GET', path: '/api/rounds/:no/list', who: 'login', run: c => phoneList(c.db, c.user, c.params.no) },
  { method: 'POST', path: '/api/rounds/:no/lines', who: 'login', run: lines },
  { method: 'POST', path: '/api/rounds/:no/phone', who: 'login', run: c => reportPhone(c.db, c.user, c.params.no, c.body) },
  { method: 'POST', path: '/api/rounds/:no/areas/:location/finish', who: 'login', run: finish },
  { method: 'POST', path: '/api/lines/:line/files', who: 'login', run: upload },
  // the page of the round
  { method: 'GET', path: '/api/rounds/setup', who: ACCOUNTING, run: setup },
  { method: 'GET', path: '/api/rounds', who: READERS, run: c => roundList(c.db) },
  { method: 'POST', path: '/api/rounds', who: ACCOUNTING, run: open },
  { method: 'GET', path: '/api/rounds/:no', who: READERS, run: view },
  { method: 'GET', path: '/api/rounds/:no/lines', who: READERS, run: things },
  { method: 'GET', path: '/api/rounds/:no/sap', who: READERS, run: sapDates },
  { method: 'POST', path: '/api/rounds/:no/start', who: ACCOUNTING, run: c => startRound(c.db, c.user, c.params.no) },
  { method: 'POST', path: '/api/rounds/:no/delete', who: ACCOUNTING, run: erase },
  {
    method: 'POST', path: '/api/rounds/:no/areas/:location/counters',
    who: ACCOUNTING, run: counters,
  },
  { method: 'POST', path: '/api/rounds/:no/areas/:location/sign', who: ['หัวหน้าแผนก'], run: sign },
  { method: 'POST', path: '/api/rounds/:no/close', who: ACCOUNTING, run: close },
  { method: 'POST', path: '/api/lines/:line/notes', who: FOLLOWERS, run: c => addNote(c.db, c.user, c.params.line, c.body.note) },
];
