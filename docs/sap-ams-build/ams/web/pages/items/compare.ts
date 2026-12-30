// Where AMS and the copy from SAP say different things about one item.
import type { ItemPage } from '../../../shared/types.ts';

/** SAP keeps capitals and fills numbers up with zeros: W-02 and w-02, or 815 and 000815, are the same. */
const plain = (v: string | null | undefined) => (v ?? '').toUpperCase().replace(/^0+(?=\d*$)/, '');

export interface Difference { field: string; ams: string | null; sap: string | null }
export function differences(i: ItemPage): Difference[] {
  const { sap, number } = i;
  // one record for 50 chairs, or a line under construction, has no place of its own that could differ
  if (!sap || number?.items !== 1 || sap.assetClass === '00004000') return [];
  if (i.openRequest?.status === 'รอบัญชี') return [];   // accounting is about to enter it
  const pairs: [string, string | null | undefined, string | null | undefined][] = [
    ['plant', i.plant, sap.plant], ['location', i.location, sap.location], ['room', i.room, sap.room],
    ['holder_no', i.holderNo, sap.holderNo], ['tag_no', i.tagNo, sap.tagNo], ['serial_no', i.serialNo, sap.serialNo],
  ];
  return pairs.filter(([, ams, copy]) => plain(ams) !== plain(copy))
    .map(([field, ams, copy]) => ({ field, ams: ams ?? null, sap: copy ?? null }));
}
