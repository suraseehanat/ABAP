// Where AMS and the copy from SAP say different things about one item. The daily run asks by the same rules.
import { agree, UNDER_CONSTRUCTION } from '../../../shared/sap.ts';
import type { ItemPage } from '../../../shared/types.ts';

export interface Difference { field: string; ams: string | null; sap: string | null }
export function differences(i: ItemPage): Difference[] {
  const { sap, number } = i;
  // one record for 50 chairs, or a line under construction, has no place of its own that could differ
  if (!sap || number?.items !== 1 || sap.assetClass === UNDER_CONSTRUCTION) return [];
  if (i.openRequest?.status === 'รอบัญชี') return [];   // accounting is about to enter it
  const pairs: [string, string | null | undefined, string | null | undefined][] = [
    ['plant', i.plant, sap.plant], ['location', i.location, sap.location], ['room', i.room, sap.room],
    ['holder_no', i.holderNo, sap.holderNo], ['tag_no', i.tagNo, sap.tagNo], ['serial_no', i.serialNo, sap.serialNo],
  ];
  return pairs.filter(([field, ams, copy]) => !agree(field, ams, copy))
    .map(([field, ams, copy]) => ({ field, ams: ams ?? null, sap: copy ?? null }));
}
