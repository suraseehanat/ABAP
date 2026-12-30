// Every failure of a call to SAP becomes one of seven kinds, and the kind tells who has to do something.
export type SapErrorKind = 'unreachable' | 'login' | 'service' | 'not_found' | 'no_permission' | 'no_location' | 'refused';

export class SapError extends Error {
  kind: SapErrorKind; id?: string; no?: string;       // AA/003: message class and number of SAP
  constructor(kind: SapErrorKind, message: string, id?: string, no?: string) {
    super(message);
    this.kind = kind; this.id = id; this.no = no;
  }
}

// The reasons our own ABAP gives (ZCX_AMS_ASSET). A detail may follow: "Asset not found: 000000200012-0000"
const OURS: [string, SapErrorKind][] = [
  ['Asset not found', 'not_found'],
  ['No assets in this company code', 'not_found'],
  ['No authorization for this asset', 'no_permission'],
  ['No location for this date', 'no_location'],
];

export function sortError(method: string, status: number, body: any): SapError {
  const text: string = body?.error?.message?.value ?? `HTTP ${status}`;
  const [, id, no] = /^(.+)\/(\d{3})$/.exec(body?.error?.code ?? '') ?? [];
  return new SapError(kindOf(method, status, text, id), text, id, no);
}
function kindOf(method: string, status: number, text: string, id?: string): SapErrorKind {
  const ours = OURS.find(([start]) => text.startsWith(start));
  if (ours) return ours[1];
  if (status === 401) return 'login';
  if (status === 404 && id === 'ZAMS') return 'not_found';         // our service for changes never got this message
  if ([502, 503, 504].includes(status)) return 'unreachable';      // something between AMS and SAP answered, not SAP
  if (status === 400 && method === 'POST') return 'refused';       // SAP has checked the change and does not want it
  return 'service';
}
