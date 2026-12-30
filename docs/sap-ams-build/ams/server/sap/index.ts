// Everything AMS wants from SAP, in the words of AMS. If SAP is reached in another way one day, only this folder changes.
import { connect, systemFromEnv, type System } from './client.ts';
import {
  fromChange, toAsset, toCostCenter, toLocation, toPlant, toPosted, toResult,
  type Change, type ChangeResult, type PostedRow, type SapAssetRow,
} from './convert.ts';
import { SapError } from './error.ts';
import type { AssetKey } from '../../shared/types.ts';

export { SapError };
export type { Change, ChangeResult, PostedRow, SapAssetRow };

const service = (name: string) => `/sap/opu/odata/sap/ZAMS_${name}_V1_SRV`;
const JSON_PLEASE = '$format=json';
const quoted = (v: string) => `'${v.replaceAll("'", "''")}'`;
const inKey = (v: string) => encodeURIComponent(quoted(v));
const list = (name: string, set: string, filter?: string) =>
  `${service(name)}/${set}?${filter ? `$filter=${encodeURIComponent(filter)}&` : ''}${JSON_PLEASE}`;
const one = (name: string, set: string, key: string) => `${service(name)}/${set}(${key})?${JSON_PLEASE}`;

export function sapOn(settings: () => System) {
  const { read, readList, write } = connect(settings);
  return {
    /** One asset as it is on this day. Somebody is waiting for it at the screen, so it gets little time. */
    asset: async (a: AssetKey, day: string): Promise<SapAssetRow> => toAsset(await read(one('ASSET', 'AssetSet',
      `company_code=${inKey(a.companyCode)},asset_no=${inKey(a.assetNo)},sub_no=${inKey(a.subNo)}`
      + `,key_date=datetime'${day}T00%3A00%3A00'`), 5)),
    /** All assets of a company as they are on this day, with the plan for the end of its year. */
    assets: async (company: string, day: string): Promise<SapAssetRow[]> => (await readList(list('ASSET', 'AssetSet',
      `company_code eq ${quoted(company)} and key_date eq datetime'${day}T00:00:00'`))).map(toAsset),
    /** What is posted up to the end of a period. */
    values: async (company: string, area: string, year: number, period: number): Promise<PostedRow[]> =>
      (await readList(list('VALUE', 'PostedValueSet', `company_code eq ${quoted(company)} and area eq ${quoted(area)}`
        + ` and fiscal_year eq '${year}' and period eq '${String(period).padStart(3, '0')}'`))).map(toPosted),
    codes: async () => ({
      plants: (await readList(list('CODE', 'PlantSet'))).map(toPlant),
      locations: (await readList(list('CODE', 'LocationSet'))).map(toLocation),
      costCenters: (await readList(list('CODE', 'CostCenterSet'))).map(toCostCenter),
    }),
    /** Writes one change. After "unreachable" nobody knows whether SAP has done it: ask changeResult before sending again. */
    change: async (c: Change): Promise<ChangeResult> => {
      const answer = await write(service('CHANGE'), 'ChangeSet', fromChange(c));
      if (!answer?.message_id) throw new SapError('service', 'SAP answered without a result');
      return toResult(answer);
    },
    /** What SAP answered to this message_id before, or null when it never got it. */
    changeResult: async (messageId: string): Promise<ChangeResult | null> => {
      try { return toResult(await read(one('CHANGE', 'ChangeSet', inKey(messageId)))); }
      catch (e) { if (e instanceof SapError && e.kind === 'not_found') return null; throw e; }
    },
  };
}
export const sap = sapOn(systemFromEnv);
