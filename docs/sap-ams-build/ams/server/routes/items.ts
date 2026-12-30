// Everything people look up: the list, one item, its values, its history and its files.
// Rights are cut here. The screen shows what it gets and never has to hide anything.
import { tagFromScan } from '../../shared/tag.ts';
import type { ItemList, ItemPage, ItemValues, Places, SapNumber, SapValue, User, ValueTotal } from '../../shared/types.ts';
import { has, holds, looksAfter } from '../auth.ts';
import { today } from '../clock.ts';
import type { Db } from '../db.ts';
import { addFile } from '../files.ts';
import { historyOf } from '../history.ts';
import { AppError, need, type Ctx, type Route } from '../http.ts';
import { fileFor, filesOf, WHOLE } from '../item-files.ts';
import { changeItem, findItems, itemByTag, itemRow, maySee, maySeeMoney, toItem } from '../items.ts';
import { enqueue } from '../outbox.ts';
import { todo } from '../todo.ts';

type Row = Record<string, any>;
const PAGE = 30, RETIRED = 'ตัดออกแล้ว';
const thai = new Intl.Collator('th');                 // เก้าอี้ sorts under ก, not every database can do that
const placeOf = (r: Row) => ({ plant: r.plant, location: r.location, holderNo: r.holder_no });

async function find(c: Ctx, full = true): Promise<Row> {
  const r = await itemRow(c.db, c.params.id);
  need(r, 404, 'item_not_found');
  need(!full || maySee(r!, c.user), 403, 'item_hidden');
  return r!;
}

// ---------- the list
const COLUMN = { location: 'location', room: 'room', holder: 'holder_no', category: 'category' };

function filter(query: URLSearchParams) {
  const params: unknown[] = [], where = ['true'];
  const $ = (value: unknown) => `$${params.push(value)}`;
  for (const [name, column] of Object.entries(COLUMN)) if (query.get(name)) where.push(`i.${column} = ${$(query.get(name))}`);
  const status = query.get('status');
  if (status === 'ยังไม่ตัดออก') where.push(`i.status <> ${$(RETIRED)}`);
  else if (status) where.push(`i.status = ${$(status)}`);
  for (const word of (query.get('q') ?? '').split(/\s+/).filter(Boolean)) {
    const sapNo = word.toUpperCase().replace(/^0+(?=.)/, '').replace(/-0+(?=\d)/, '-');   // 000000200012-0000 is 200012-0
    where.push(`(strpos(lower(concat_ws(' ', i.name, i.tag_no, i.serial_no, i.item_id)), ${$(word.toLowerCase())}) > 0
      or exists (select 1 from ams_sap_link x where x.item_id = i.item_id
                 and starts_with(ltrim(x.asset_no, '0') || '-' || x.sub_no::int, ${$(sapNo)})))`);
  }
  return { where: where.join(' and '), params };
}
async function list(c: Ctx): Promise<ItemList> {
  const { where, params } = filter(c.query);
  // the rights are asked per row in one place, auth.ts, so a list can never show more than the page of an item
  const rows = (await findItems(c.db, where, params)).filter(r => maySee(r, c.user));
  rows.sort((a, b) => thai.compare(a.name, b.name) || thai.compare(a.tag_no ?? '', b.tag_no ?? ''));
  const from = (Math.max(1, Math.trunc(Number(c.query.get('page'))) || 1) - 1) * PAGE;
  const page = rows.slice(from, from + PAGE), numbers = await sapNumbers(c.db, page);
  return {
    items: page.map(r => ({ ...toItem(r, c.user), number: numbers.get(r.item_id) ?? null })),
    total: rows.length, pageSize: PAGE,
    value: await totalValue(c.db, rows.filter(r => maySeeMoney(r, c.user)).map(r => r.item_id)),
  };
}
/** The newest SAP number of each item, also when it is closed: people ask for a sold machine by its number. */
async function sapNumbers(db: Db, rows: Row[]): Promise<Map<string, SapNumber>> {
  const found = await db.q<SapNumber & { itemId: string }>(
    `select distinct on (l.item_id) l.item_id as "itemId", company_code as "companyCode", asset_no as "assetNo",
            sub_no as "subNo", valid_from as "validFrom", valid_to as "validTo",
            (select count(*)::int from ams_sap_link x where x.valid_to is null
                and (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no)) as items
     from ams_sap_link l where l.item_id = any($1) order by l.item_id, valid_from desc`, [rows.map(r => r.item_id)]);
  return new Map(found.map(({ itemId, ...number }) => [itemId, number]));
}

// ---------- amounts
// posted values of a period stay hidden until accounting has published it
const PUBLISHED = `not (a.value_type = 'posted' and exists (
  select 1 from ams_period p where p.company_code = a.company_code and p.area = a.area and p.published_at is null
     and p.fiscal_year = extract(year from a.value_date) and p.period = extract(month from a.value_date)))`;

/** Adds up SAP numbers, not items: 50 chairs with one number are worth 60,000 once. */
async function totalValue(db: Db, itemIds: string[]): Promise<ValueTotal | null> {
  const row = await db.one<ValueTotal>(
    `select a.company_code as "companyCode", a.area, a.value_type as "valueType", a.value_date as "valueDate",
            max(a.read_at) as "readAt", count(*)::int as numbers, sum(a.nbv) as nbv
     from ams_sap_asset a join ams_company c on c.company_code = a.company_code and c.main_area = a.area
     where ${PUBLISHED} and exists (
       select 1 from ams_sap_link l where (l.company_code, l.asset_no, l.sub_no) = (a.company_code, a.asset_no, a.sub_no)
          and l.item_id = any($1) and l.valid_from <= a.value_date and (l.valid_to is null or l.valid_to >= a.value_date))
     group by 1, 2, 3, 4 order by a.value_type = 'posted' desc, a.value_date desc limit 1`, [itemIds]);
  return row ?? null;
}
async function values(c: Ctx): Promise<ItemValues> {
  const r = await find(c);
  need(maySeeMoney(r, c.user), 403, 'item_no_money');
  const number = (await sapNumbers(c.db, [r])).get(r.item_id) ?? null;
  if (!number) return { number, values: [] };
  return { number, values: await c.db.q<SapValue>(
    `select distinct on (a.area <> main_area, a.area, a.value_type) a.area, a.value_type as "valueType",
            a.value_date as "valueDate", a.apc, a.nbv, a.period_dep as "periodDep", a.read_at as "readAt"
     from ams_sap_asset a join ams_company using (company_code)
     where (a.company_code, a.asset_no, a.sub_no) = ($1, $2, $3) and (a.area = main_area or $4) and ${PUBLISHED}
     order by a.area <> main_area, a.area, a.value_type desc, a.value_date desc`,
    [number.companyCode, number.assetNo, number.subNo, has(c.user, 'บัญชีสินทรัพย์')]) };
}

// ---------- one item
async function itemPage(c: Ctx, r: Row): Promise<ItemPage> {
  const answer = { ...toItem(r, c.user), photo: await wholePhoto(c.db, r.item_id), may: mayDo(c.user, r) };
  if (!answer.may.see) return answer;
  const number = (await sapNumbers(c.db, [r])).get(r.item_id) ?? null;
  const request = await c.db.one<NonNullable<ItemPage['openRequest']>>(
    `select request_no as "requestNo", type,
            case when status = 'รออนุมัติ' and approved_by is not null then 'รอรับของ' else status end as status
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
  [itemId, WHOLE]))?.file_id ?? null;

function mayDo(u: User, r: Row): ItemPage['may'] {
  const alive = r.status !== RETIRED, keeper = alive && looksAfter(u, placeOf(r)), holder = alive && holds(u, placeOf(r));
  const canGo = !['หาไม่เจอ', 'รอตัดออก'].includes(r.status);              // what nobody finds cannot be moved, only written off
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
const realDay = (v: string) => /^\d{4}-\d\d-\d\d$/.test(v) && new Date(v).toJSON()?.startsWith(v);
const SAP_SERIAL = 18;                                // a longer number stays in AMS

async function correct(c: Ctx) {
  await c.db.tx(async db => {
    await db.q('select 1 from ams_item where item_id = $1 for update', [c.params.id]);     // two keepers take turns
    const r = await find({ ...c, db }), to: Record<string, string | null> = {};
    need(looksAfter(c.user, placeOf(r)), 403, 'item_keeper_only');
    need(r.status !== RETIRED, 409, 'item_closed');
    for (const [field, [column, longest]] of Object.entries(CORRECT)) {
      const change = c.body?.[field], now = String(change?.now ?? '').trim() || null;
      if (!change) continue;
      need((now?.length ?? 0) <= longest, 400, 'item_bad_value');
      need(now || column !== 'name', 400, 'item_name_needed');
      need(!now || column !== 'warranty_end' || realDay(now), 400, 'item_bad_date');
      need(r[column] === (change.was || null) || r[column] === now, 409, 'item_changed');  // the same correction twice is fine
      to[column] = now;
    }
    await changeItem(db, r.item_id, to, c.user.userId);
    const serial = to.serial_no;
    if (serial !== undefined && serial !== r.serial_no && (serial?.length ?? 0) <= SAP_SERIAL) await enqueue(db,
      { kind: 'เลขป้ายและ serial number', itemId: r.item_id, effectiveOn: today(), payload: { serial_no: serial } });
  });
  return itemPage(c, await find(c));
}

async function history(c: Ctx) {
  const r = await find(c);
  return historyOf(c.db, r.item_id, maySeeMoney(r, c.user));
}
async function upload(c: Ctx) {
  const r = await find(c), kind = c.query.get('kind') ?? '';
  const docNo = c.query.get('doc_no') || null, docDate = c.query.get('doc_date') || null;
  need(mayDo(c.user, r).attach, 403, 'no_right');
  need(kind && kind.length <= 40 && (docNo?.length ?? 0) <= 40, 400, 'item_bad_value');
  need(!docDate || realDay(docDate), 400, 'item_bad_date');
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
  { method: 'GET', path: '/api/items/:id/files', who: 'login', run: async c => filesOf(c.db, (await find(c)).item_id) },
  { method: 'POST', path: '/api/items/:id/files', who: 'login', run: upload },
  { method: 'GET', path: '/api/files/:id', who: 'login', run: openFile },
  { method: 'GET', path: '/api/tags/:tag', who: 'login', run: byTag },
  { method: 'GET', path: '/api/places', who: 'login', run: places },
];
