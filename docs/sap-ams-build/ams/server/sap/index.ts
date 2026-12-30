// Everything AMS wants from SAP, in the words of AMS. If SAP
// is reached in another way one day, only this folder changes.
import { connect, systemFromEnv, type System } from './client.ts';
import {
  fromChange, toAsset, toCostCenter, toLocation, toPlant, toPosted, toResult,
  type Change, type ChangeResult, type PostedRow, type SapAssetRow,
} from './convert.ts';
import { SapError, type SapErrorKind } from './error.ts';
import type { AssetKey } from '../../shared/types.ts';

export { SapError };
export type { Change, ChangeResult, PostedRow, SapAssetRow, SapErrorKind };

const service = (name: string) => `/sap/opu/odata/sap/ZAMS_${name}_V1_SRV`;
const JSON_PLEASE = '$format=json';
const quoted = (v: string) => `'${v.replaceAll("'", "''")}'`;
const inKey = (v: string) => encodeURIComponent(quoted(v));
const list = (name: string, set: string, filter?: string) =>
  `${service(name)}/${set}?${filter ? `$filter=${encodeURIComponent(filter)}&` : ''}${JSON_PLEASE}`;
const one = (name: string, set: string, key: string) => `${service(name)}/${set}(${key})?${JSON_PLEASE}`;

/** An answer to another question is worse than none: AMS
 *  would write it over the wrong asset or the wrong month. */
function fits<T>(answer: T, ok: boolean): T {
  if (!ok) throw new SapError('service', 'SAP answered another question');
  return answer;
}

export function sapOn(settings: () => System) {
  const { read, readList, write } = connect(settings);
  return {
    /** One asset as it is on this day. Somebody is waiting for it at the screen, so it gets little time. */
    asset: async (k: AssetKey, day: string): Promise<SapAssetRow> => {
      const key = `company_code=${inKey(k.companyCode)},asset_no=${inKey(k.assetNo)},sub_no=${inKey(k.subNo)}`;
      const a = toAsset(await read(one('ASSET', 'AssetSet', `${key},key_date=datetime'${day}T00%3A00%3A00'`), 5));
      return fits(a, a.company_code === k.companyCode && a.asset_no === k.assetNo && a.sub_no === k.subNo);
    },
    /** All assets of a company as they are on this day, with the plan for the end of its year. */
    assets: async (company: string, day: string): Promise<SapAssetRow[]> => {
      const which = `company_code eq ${quoted(company)} and key_date eq datetime'${day}T00:00:00'`;
      const rows = (await readList(list('ASSET', 'AssetSet', which))).map(toAsset);
      return fits(rows, rows.every(r => r.company_code === company));
    },
    /** What is posted up to the end of a period. */
    values: async (company: string, area: string, year: number, period: number): Promise<PostedRow[]> => {
      const month = String(period).padStart(2, '0');
      const rows = (await readList(list('VALUE', 'PostedValueSet', `company_code eq ${quoted(company)}`
        + ` and area eq ${quoted(area)} and fiscal_year eq '${year}' and period eq '0${month}'`))).map(toPosted);
      return fits(rows, rows.every(r =>
        r.company_code === company && r.area === area && r.value_date?.startsWith(`${year}-${month}`)));
    },
    codes: async () => ({
      plants: (await readList(list('CODE', 'PlantSet'))).map(toPlant),
      locations: (await readList(list('CODE', 'LocationSet'))).map(toLocation),
      costCenters: (await readList(list('CODE', 'CostCenterSet'))).map(toCostCenter),
    }),
    /** Writes one change. After "unreachable" nobody knows whether SAP has
     *  done it. The same message_id may simply be sent again: SAP then gives
     *  its old answer. changeResult is for somebody who wants to cancel. */
    change: async (c: Change): Promise<ChangeResult> => {
      const answer = await write(service('CHANGE'), 'ChangeSet', fromChange(c));
      if (!answer?.message_id) throw new SapError('service', 'SAP answered without a result');
      return fits(toResult(answer), String(answer.message_id) === c.message_id);
    },
    /** What SAP answered to this message_id before, or null when it never got it. */
    changeResult: async (messageId: string): Promise<ChangeResult | null> => {
      try { return toResult(await read(one('CHANGE', 'ChangeSet', inKey(messageId)))); }
      catch (e) { if (e instanceof SapError && e.kind === 'not_found') return null; throw e; }
    },
  };
}
export const sap = sapOn(systemFromEnv);
