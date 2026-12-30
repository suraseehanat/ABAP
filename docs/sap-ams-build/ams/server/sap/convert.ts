// The only place where values of SAP become values of AMS.
// The rest of AMS never sees a cut zero or a /Date(...)/.
import { SapError } from './error.ts';

type Raw = Record<string, any>;                       // one entity as SAP Gateway sends it
/** SAP keeps 000000200012, the service may send 200012. A code with letters is never filled up. */
export const zeros = (v: string, length: number) => /^\d+$/.test(v) ? v.padStart(length, '0') : v;
const code = (v: string | null, length: number) => v ? zeros(v, length) : null;
/** An empty field of SAP is a blank, in AMS it is null. */
const text = (v: string | null) => v?.trim() || null;
/** /Date(1800489600000)/ is midnight in UTC, whatever the
 *  clock of this server says. "No date" arrives as null. */
const day = (v: string | null) => v ? new Date(Number(/-?\d+/.exec(v)![0])).toISOString().slice(0, 10) : null;
export const sapDay = (iso: string | null | undefined) => iso ? `/Date(${Date.parse(iso)})/` : null;

/** Amounts stay text, so that no satang is lost, and always have
 *  the same number of places, so that they can be compared. */
function decimal(d: Raw, field: string, places = 2): string {
  const [, whole, part = ''] = /^(-?\d+)(?:\.(\d*))?$/.exec(d[field]) ?? [];
  if (whole === undefined || part.length > places) throw new SapError('service', `${field} is not an amount: ${d[field]}`);
  return `${whole}.${part.padEnd(places, '0')}`;
}
/** The number of the asset. others: what has to be there as well. An empty field is an answer,
 *  but a service that is older than AMS leaves a field out, and every asset would seem to
 *  have lost its holder. */
const key = (d: Raw, others: string[]) => {
  if (!d.company_code || !d.asset_no) throw new SapError('service', 'SAP answered without an asset number');
  const missing = ['sub_no', ...others].find(field => d[field] === undefined);
  if (missing) throw new SapError('service', `${missing} is missing in the answer`);
  return { company_code: d.company_code as string, asset_no: zeros(d.asset_no, 12), sub_no: zeros(d.sub_no, 4) };
};

/** One asset with the plan for the end of its year. The names are the columns of ams_sap_asset. */
export type SapAssetRow = ReturnType<typeof toAsset>;
const ASSET = [
  'asset_class', 'description', 'cost_center', 'plant', 'location', 'room', 'holder_no', 'tag_no',
  'serial_no', 'first_acq_date', 'deactivation_date', 'completeness', 'dep_key', 'life_years',
  'life_periods', 'dep_start', 'plan_date', 'orig_asset',
];
export const toAsset = (d: Raw) => ({
  ...key(d, ASSET), asset_class: zeros(d.asset_class, 8), description: d.description as string,
  cost_center: code(d.cost_center, 10), plant: text(d.plant), location: text(d.location), room: text(d.room),
  holder_no: /^0*$/.test(d.holder_no) ? null : zeros(d.holder_no, 8),
  tag_no: text(d.tag_no), serial_no: text(d.serial_no)?.replace(/^0+(?=\d+$)/, '') ?? null,
  quantity: decimal(d, 'quantity', 3), first_acq_date: day(d.first_acq_date), deactivation_date: day(d.deactivation_date),
  completeness: Number(d.completeness), dep_key: text(d.dep_key), life_years: Number(d.life_years),
  life_periods: Number(d.life_periods), dep_start: day(d.dep_start),
  value_date: day(d.plan_date), apc: decimal(d, 'plan_apc'), nbv: decimal(d, 'plan_nbv'), orig_asset: text(d.orig_asset),
});

export type PostedRow = ReturnType<typeof toPosted>;
export const toPosted = (d: Raw) => ({
  ...key(d, ['area', 'value_date', 'asset_class']), area: d.area as string,
  value_date: day(d.value_date), asset_class: zeros(d.asset_class, 8),
  apc: decimal(d, 'apc'), accum_depr: decimal(d, 'accum_depr'), nbv: decimal(d, 'nbv'), period_dep: decimal(d, 'period_dep'),
});

export const toPlant = (d: Raw) => ({
  plant: d.plant as string, company_code: d.company_code as string, name: d.name as string,
});
export const toLocation = (d: Raw) => ({ plant: d.plant as string, location: d.location as string, name: d.name as string });
export const toCostCenter = (d: Raw) => ({
  controlling_area: d.controlling_area as string, cost_center: zeros(d.cost_center, 10),
  // 9999-12-31 is part of the key
  valid_to: day(d.valid_to), valid_from: day(d.valid_from), name: d.name as string,
});

/** What AMS wants to change in one asset. fields says which columns
 *  are meant: "room" with an empty room empties the room. */
export interface Change {
  message_id: string; kind: 'MOVE' | 'TAG' | 'COUNT'; company_code: string; asset_no: string; sub_no: string;
  effective_on: string; fields: string;
  location?: string | null; room?: string | null; holder_no?: string | null; tag_no?: string | null; serial_no?: string | null;
  counted_on?: string | null; count_note?: string | null; test_run?: 'X';
}
/** Empty columns are left out, SAP Gateway takes no null for a text. */
export const fromChange = (c: Change) => Object.fromEntries(Object.entries(
  { ...c, effective_on: sapDay(c.effective_on), counted_on: sapDay(c.counted_on) }).filter(([, v]) => v));

/** done: SAP has read the asset again and it says what we
 *  wanted. written: something really had to be changed. */
export interface ChangeResult { done: boolean; written: boolean; changedAt: string | null }
export const toResult = (d: Raw): ChangeResult =>
  ({ done: d.done === 'X', written: d.written === 'X', changedAt: d.changed_at || null });
