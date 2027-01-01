import type { SapCopy } from '../shared/types.ts';

export interface AssetKey { companyCode: string; assetNo: string; subNo: string }
export class SapError extends Error {
  kind: 'not_found' | 'no_permission' | 'no_location' | 'login' | 'service' | 'unreachable';
  constructor(kind: SapError['kind'], message: string) { super(message); this.kind = kind; }
}

const CLIENT = process.env.SAP_CLIENT ? `&sap-client=${process.env.SAP_CLIENT}` : '';
const sapUrl = () => process.env.SAP_URL ?? 'http://localhost:8000';
const SERVICE = '/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV';
const LOGIN = 'Basic ' + Buffer.from(`${process.env.SAP_USER ?? 'AMSRFC01'}:${process.env.SAP_PASSWORD ?? 'demo'}`).toString('base64');

/** Today in Thailand as 2027-02-16, whatever clock the server runs on. */
export const today = (now = new Date()) =>
  new Intl.DateTimeFormat('en-CA', { timeZone: 'Asia/Bangkok' }).format(now);

/** SAP keeps 000000200012, but SAP Gateway may send 200012. Codes with letters stay as they are. */
const zeros = (value: string, length: number) => /^\d+$/.test(value) ? value.padStart(length, '0') : value;

// the texts of ZCX_AMS_ASSET: only these mean that our own ABAP has answered
const OUR_ERRORS: Record<string, SapError['kind']> = {
  'Asset not found': 'not_found',
  'No authorization for this asset': 'no_permission',
  'No location for this date': 'no_location',
};
let loginRefused = false;

export async function readAsset(key: AssetKey, keyDate: string): Promise<Omit<SapCopy, 'readAt'>> {
  const path = `${SERVICE}/AssetSet(company_code='${key.companyCode}',asset_no='${key.assetNo}'`
    + `,sub_no='${key.subNo}',key_date=datetime'${keyDate}T00%3A00%3A00')?$format=json${CLIENT}`;
  if (loginRefused) throw new SapError('login', 'stopped after a refused login, restart AMS with the right password');
  let res: Response;
  try {
    res = await fetch(sapUrl() + path, {
      headers: { authorization: LOGIN, accept: 'application/json' },
      signal: AbortSignal.timeout(5000),
    });
  } catch (e) {
    throw new SapError('unreachable', String((e as Error).cause ?? e));
  }
  const body = await res.json().catch(() => null);
  if (res.status === 401) loginRefused = true;      // more attempts would lock the user in SAP
  if (!res.ok) {
    const why = body?.error?.message?.value ?? `HTTP ${res.status}`;
    throw new SapError(OUR_ERRORS[why] ?? (res.status === 401 ? 'login' : 'service'), why);
  }
  const d = body?.d;
  if (!d?.asset_no) throw new SapError('service', 'SAP answered 200 without an asset');
  return {
    companyCode: d.company_code, assetNo: zeros(d.asset_no, 12), subNo: zeros(d.sub_no, 4),
    description: d.description, costCenter: zeros(d.cost_center, 10),
    plant: d.plant, location: d.location, room: d.room,
  };
}
