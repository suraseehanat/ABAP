// Everything people look up: the list, one item, its values, its history and its files.
// Rights are cut here. The screen shows what it gets and never has to hide anything.
import { isDay } from '../../shared/day.ts';
import { tagFromScan } from '../../shared/tag.ts';
import { WHOLE_PHOTO, type ItemList, type ItemPage, type Places, type User } from '../../shared/types.ts';
import { has, holds, looksAfter } from '../auth.ts';
import { today } from '../clock.ts';
import type { Db } from '../db.ts';
import { addFile } from '../files.ts';
import { historyOf } from '../history.ts';
import { AppError, need, type Ctx, type Route } from '../http.ts';
import { fileFor, filesOf, ITEM_FILES } from '../item-files.ts';
import { sapNumbers, totalValue, valuesOf } from '../item-values.ts';
import { changeItem, findItems, itemByTag, itemRow, maySee, maySeeMoney, toItem } from '../items.ts';
import { enqueue } from '../outbox.ts';
import { SHOWN_STATUS } from '../request-rules.ts';
import { todo } from '../todo.ts';

type Row = Record<string, any>;
const PAGE = 30, RETIRED = 'ตัดออกแล้ว';
// เก้าอี้ sorts under ก, not every database can do that. In Thai a blank counts only when we say so
const thai = new Intl.Collator('th', { ignorePunctuation: false });
const placeOf = (r: Row) => ({ plant: r.plant, location: r.location, holderNo: r.holder_no });

async function find(c: Ctx, full = true): Promise<Row> {
  const r = await itemRow(c.db, c.params.id);
  need(r, 404, 'item_not_found');
  need(!full || maySee(r!, c.user), 403, 'item_hidden');
  return r!;
}

// ---------- the list
// two plants can use the same code for a location, so the pages send the plant with it
const COLUMN = {
  plant: 'plant', location: 'location', room: 'room', holder: 'holder_no', category: 'category',
};

function filter(query: URLSearchParams) {
  const params: unknown[] = [], where = ['true'];
  const $ = (value: unknown) => `$${params.push(value)}`;
  for (const [name, column] of Object.entries(COLUMN))
    if (query.get(name)) where.push(`i.${column} = ${$(query.get(name))}`);
  const status = query.get('status');
  if (status === 'ยังไม่ตัดออก') where.push(`i.status <> ${$(RETIRED)}`);
  else if (status) where.push(`i.status = ${$(status)}`);
  // the pages write 1000 / 200012-0, with the company in front
  const typed = (query.get('q') ?? '').slice(0, 100).replace(/(^|\s)\w{4}\s*\/\s*(?=\d)/g, '$1');
  // every word is one more question for the database, and a thousand of them would keep it busy for a minute
  for (const word of typed.split(/\s+/).filter(Boolean)) {
    // 000000200012-0000 is 200012-0
    const sapNo = word.toUpperCase().replace(/^0+(?=.)/, '').replace(/-0+(?=\d)/, '-');
    where.push(`(strpos(lower(concat_ws(' ', i.name, i.tag_no, i.serial_no, i.item_id)), ${$(word.toLowerCase())}) > 0
      or exists (select 1 from ams_sap_link x where x.item_id = i.item_id
                 and starts_with(ltrim(x.asset_no, '0') || '-' || x.sub_no::int, ${$(sapNo)})))`);
  }
  return { where: where.join(' and '), params };
}
async function list(c: Ctx): Promise<ItemList> {
  const { where, params } = filter(c.query);
  // the rights are asked per row in one place, auth.ts, so
  // a list can never show more than the page of an item
  const rows = (await findItems(c.db, where, params)).filter(r => maySee(r, c.user));
  rows.sort((a, b) => thai.compare(a.name, b.name) || thai.compare(a.tag_no ?? '', b.tag_no ?? ''));
  const from = (Math.max(1, Math.trunc(Number(c.query.get('page'))) || 1) - 1) * PAGE;
  const page = rows.slice(from, from + PAGE), numbers = await sapNumbers(c.db, page.map(r => r.item_id));
  return {
    items: page.map(r => ({ ...toItem(r, c.user), number: numbers.get(r.item_id) ?? null })),
    total: rows.length, pageSize: PAGE,
    value: await totalValue(c.db, rows.filter(r => maySeeMoney(r, c.user)).map(r => r.item_id)),
  };
}

// ---------- one item
async function itemPage(c: Ctx, r: Row): Promise<ItemPage> {
  const answer = { ...toItem(r, c.user), photo: await wholePhoto(c.db, r.item_id), may: mayDo(c.user, r) };
  if (!answer.may.see) return answer;
  const number = (await sapNumbers(c.db, [r.item_id])).get(r.item_id) ?? null;
  const request = await c.db.one<NonNullable<ItemPage['openRequest']>>(
    `select request_no as "requestNo", type,
            ${SHOWN_STATUS} as status
     from ams_request join ams_request_item using (request_no)
     where item_id = $1 and status in ('ร่าง', 'รออนุมัติ', 'รอบัญชี') order by requested_on desc, request_no desc limit 1`,
    [r.item_id]);
  const message = await c.db.one(
    `select status from ams_outbox where (company_code, asset_no, sub_no) = ($1, $2, $3) and status in ('รอส่ง', 'SAP ไม่รับ')
     order by message_id limit 1`, [number?.companyCode, number?.assetNo, number?.subNo]);
  const costCenter = await c.db.one(
    'select name from ams_ref_cost_center where cost_center = $1 and $2 between valid_from and valid_to',
    [r.cost_center, today()]);
  return {
    ...answer, number, openRequest: request ?? null,
    sending: message?.status ?? null, costCenterName: costCenter?.name ?? null,
    related: await c.db.q(`select item_id as "itemId", name, tag_no as "tagNo" from ams_item
                           where item_id = $1 or parent_item_id = $2 order by item_id`, [r.parent_item_id, r.item_id]),
  };
}
const wholePhoto = async (db: Db, itemId: string): Promise<number | null> => (await db.one(
  `select file_id from ams_file where item_id = $1 and kind = $2 and mime like 'image/%' order by file_id desc limit 1`,
  [itemId, WHOLE_PHOTO]))?.file_id ?? null;

function mayDo(u: User, r: Row): ItemPage['may'] {
  const alive = r.status !== RETIRED, keeper = alive && looksAfter(u, placeOf(r)), holder = alive && holds(u, placeOf(r));
  // what nobody finds cannot be moved, only written off
  const canGo = !['หาไม่เจอ', 'รอตัดออก'].includes(r.status);
  return {
    see: maySee(r, u), money: maySeeMoney(r, u), correct: keeper, move: keeper && canGo, handOver: (keeper || holder) && canGo,
    writeOff: keeper && r.status === 'หาไม่เจอ',
    attach: keeper || holder || (alive && has(u, 'บัญชีสินทรัพย์')),
  };
}
async function byTag(c: Ctx) {
  const tag = tagFromScan(c.params.tag);
  need(tag, 400, 'bad_number');
  const r = await itemByTag(c.db, tag!);
  if (r) return itemPage(c, r);
  const t = await c.db.one('select closed_on from ams_tag where tag_no = $1', [tag]);
  throw new AppError(404, !t ? 'tag_unknown' : t.closed_on ? 'tag_closed' : 'tag_reserved');
}

// ---------- corrections by the keeper. Each field comes as { was, now }: was is what the keeper saw on the screen
const CORRECT: Record<string, [column: string, longest: number]> = {
  name: ['name', 100], category: ['category', 40], serialNo: ['serial_no', 30], warrantyEnd: ['warranty_end', 10],
};

async function correct(c: Ctx) {
  await c.db.tx(async db => {
    // two keepers take turns
    await db.q('select 1 from ams_item where item_id = $1 for update', [c.params.id]);
    const r = await find({ ...c, db }), to: Record<string, string | null> = {};
    need(looksAfter(c.user, placeOf(r)), 403, 'item_keeper_only');
    need(r.status !== RETIRED, 409, 'item_closed');
    for (const [field, [column, longest]] of Object.entries(CORRECT)) {
      const change = c.body[field];
      if (!change) continue;
      need(change.now == null || (typeof change.now === 'string' && change.now.length <= longest), 400, 'item_bad_value');
      const now = change.now?.trim() || null;
      need(now || column !== 'name', 400, 'item_name_needed');
      need(!now || column !== 'warranty_end' || isDay(now), 400, 'item_bad_date');
      // the same correction twice is fine
      need(r[column] === (change.was || null) || r[column] === now, 409, 'item_changed');
      to[column] = now;
    }
    await changeItem(db, r.item_id, to, c.user.userId);
    if (to.serial_no !== undefined && to.serial_no !== r.serial_no) await enqueue(db, {
      kind: 'เลขป้ายและ serial number', itemId: r.item_id, effectiveOn: today(), payload: { serial_no: to.serial_no },
    });
  });
  return itemPage(c, await find(c));
}

async function values(c: Ctx) {
  const r = await find(c);
  need(maySeeMoney(r, c.user), 403, 'item_no_money');
  return valuesOf(c.db, r.item_id, has(c.user, 'บัญชีสินทรัพย์'));
}
async function history(c: Ctx) {
  const r = await find(c);
  return historyOf(c.db, r.item_id, maySeeMoney(r, c.user));
}
async function files(c: Ctx) {
  const r = await find(c);
  return filesOf(c.db, r.item_id, maySeeMoney(r, c.user));
}
async function upload(c: Ctx) {
  const r = await find(c), kind = c.query.get('kind') ?? '';
  const docNo = c.query.get('doc_no') || null, docDate = c.query.get('doc_date') || null;
  need(mayDo(c.user, r).attach, 403, 'no_right');
  need(ITEM_FILES.includes(kind), 400, 'item_file_kind');
  need((docNo?.length ?? 0) <= 40, 400, 'item_bad_value');
  need(!docDate || isDay(docDate), 400, 'item_bad_date');
  const file = { itemId: r.item_id, kind, docNo, docDate };
  return { fileId: await addFile(c.db, file, c.req.headers['content-type'] ?? '', c.body, c.user.userId) };
}
async function openFile(c: Ctx) {
  const { mime, data } = await fileFor(c.db, c.user, c.params.id);
  c.res.writeHead(200, { 'content-type': mime, 'cache-control': 'no-store', 'x-content-type-options': 'nosniff' });
  c.res.end(data);
}

async function places(c: Ctx): Promise<Places> {
  const used = await c.db.q('select distinct category from ams_item where category is not null');
  return {
    plants: await c.db.q(`select plant, name from ams_ref_plant where status = 'ใช้อยู่' order by plant`),
    locations: await c.db.q(
      `select plant, location, l.name, coalesce(array_agg(room order by room) filter (where room is not null), '{}') as rooms
       from ams_ref_location l join ams_ref_plant p using (plant) left join ams_room using (plant, location)
       where l.status = 'ใช้อยู่' and p.status = 'ใช้อยู่' group by 1, 2, 3 order by 1, 2`),
    categories: used.map(r => r.category).sort(thai.compare),
  };
}

export const routes: Route[] = [
  { method: 'GET', path: '/api/todo', who: 'login', run: c => todo(c.db, c.user) },
  { method: 'GET', path: '/api/items', who: 'login', run: list },
  { method: 'GET', path: '/api/items/:id', who: 'login', run: async c => itemPage(c, await find(c, false)) },
  { method: 'POST', path: '/api/items/:id', who: ['ผู้ดูแลพื้นที่'], run: correct },
  { method: 'GET', path: '/api/items/:id/values', who: 'login', run: values },
  { method: 'GET', path: '/api/items/:id/history', who: 'login', run: history },
  { method: 'GET', path: '/api/items/:id/files', who: 'login', run: files },
  { method: 'POST', path: '/api/items/:id/files', who: 'login', run: upload },
  { method: 'GET', path: '/api/files/:id', who: 'login', run: openFile },
  { method: 'GET', path: '/api/tags/:tag', who: 'login', run: byTag },
  { method: 'GET', path: '/api/places', who: 'login', run: places },
];
