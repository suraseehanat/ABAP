// The SAP numbers of items and what stands under them in the
// books. Whether a user may see amounts is asked before.
import type { ItemValues, SapNumber, SapValue, ValueTotal } from '../shared/types.ts';
import type { Db } from './db.ts';

/** The newest SAP number of each item, also when it is
 *  closed: people ask for a sold machine by its number. */
export async function sapNumbers(db: Db, itemIds: string[]): Promise<Map<string, SapNumber>> {
  const found = await db.q<SapNumber & { itemId: string }>(
    `select distinct on (l.item_id) l.item_id as "itemId", company_code as "companyCode", asset_no as "assetNo",
            sub_no as "subNo", valid_from as "validFrom", valid_to as "validTo",
            (select count(*)::int from ams_sap_link x where x.valid_to is null
                and (x.company_code, x.asset_no, x.sub_no) = (l.company_code, l.asset_no, l.sub_no)) as items
     from ams_sap_link l where l.item_id = any($1) order by l.item_id, valid_from desc`, [itemIds]);
  return new Map(found.map(({ itemId, ...number }) => [itemId, number]));
}

/** Posted values of a period stay hidden until accounting has published it. */
const PUBLISHED = `not (a.value_type = 'posted' and exists (
  select 1 from ams_period p where p.company_code = a.company_code and p.area = a.area and p.published_at is null
     and p.fiscal_year = extract(year from a.value_date) and p.period = extract(month from a.value_date)))`;

/** Adds up SAP numbers, not items: 50 chairs with one number are worth 60,000 once. */
export async function totalValue(db: Db, itemIds: string[]): Promise<ValueTotal | null> {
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

/** The newest values of one item, posted and planned. otherAreas: also area 15, the one for tax. */
export async function valuesOf(db: Db, itemId: string, otherAreas: boolean): Promise<ItemValues> {
  const number = (await sapNumbers(db, [itemId])).get(itemId) ?? null;
  if (!number) return { number, values: [] };
  return { number, values: await db.q<SapValue>(
    `select distinct on (a.area <> main_area, a.area, a.value_type) a.area, a.value_type as "valueType",
            a.value_date as "valueDate", a.apc, a.nbv, a.period_dep as "periodDep", a.read_at as "readAt"
     from ams_sap_asset a join ams_company using (company_code)
     where (a.company_code, a.asset_no, a.sub_no) = ($1, $2, $3) and (a.area = main_area or $4) and ${PUBLISHED}
     order by a.area <> main_area, a.area, a.value_type desc, a.value_date desc`,
    [number.companyCode, number.assetNo, number.subNo, otherAreas]) };
}
