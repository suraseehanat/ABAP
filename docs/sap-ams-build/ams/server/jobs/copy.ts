// The copy of SAP in ams_sap_asset. Only the readers write it, and only through this file.
import type { Db } from '../db.ts';

export type CopyRow = Record<string, any>;            // one row of ams_sap_asset, by the names of its columns
/** What SAP says about an asset, without its amounts. */
export const HEAD = [
  'asset_class', 'description', 'cost_center', 'plant', 'location', 'room', 'holder_no', 'tag_no', 'serial_no', 'quantity',
  'first_acq_date', 'deactivation_date', 'completeness', 'dep_key', 'life_years', 'life_periods', 'dep_start',
];
export const nameOf = (r: CopyRow) => `${r.company_code} ${r.asset_no}-${r.sub_no}`;
/** 200012-0, the way people write it. */
export const shortName = (assetNo: string, subNo: string) => `${assetNo.replace(/^0+(?=.)/, '')}-${Number(subNo)}`;

/** Readers compare and write one after the other. The screens go on reading. */
export const lockCopy = (t: Db) => t.q('lock table ams_sap_asset in share row exclusive mode');

/** The newest plan row of each asset, whatever its day: on 1
 *  January the plan moves on to the end of the next year. */
export async function lastPlans(t: Db, onlyAssetNo: string | null = null): Promise<Map<string, CopyRow>> {
  const rows = await t.q<CopyRow>(
    `select distinct on (company_code, asset_no, sub_no) a.* from ams_sap_asset a join ams_company using (company_code)
     where area = main_area and value_type = 'plan' and ($1::varchar is null or asset_no = $1)
     order by company_code, asset_no, sub_no, value_date desc`, [onlyAssetNo]);
  return new Map(rows.map(r => [nameOf(r), r]));
}

const FIELDS = [...HEAD, 'apc', 'nbv', 'period_dep', 'read_at'];
/** Writes the rows over the old ones of the same day, but never over something that was read later. */
export const writeCopy = (t: Db, rows: CopyRow[]) => t.q(
  `insert into ams_sap_asset select * from jsonb_populate_recordset(null::ams_sap_asset, $1::jsonb)
   on conflict (company_code, asset_no, sub_no, area, value_type, value_date)
   do update set ${FIELDS.map(f => `${f} = excluded.${f}`).join(', ')} where ams_sap_asset.read_at <= excluded.read_at`,
  [JSON.stringify(rows)]);
