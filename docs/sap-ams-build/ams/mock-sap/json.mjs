// An ABAP row as OData V2 writes it in JSON.
import { abap } from './abap.mjs';

const { Date: AbapDate, Packed } = abap.types;

// These fields have the conversion exit ALPHA in the ABAP Dictionary: SAP Gateway cuts leading zeros on the way out,
// unless the service switches that off. SAP_ZEROS=1 plays such a service.
const ALPHA = new Set(['asset_no', 'sub_no', 'asset_class', 'serial_no', 'cost_center']);
const cut = (name, v) => ALPHA.has(name) && process.env.SAP_ZEROS !== '1' ? v.replace(/^0+(?=\d+$)/, '') : v;
const iso = d => `${d.slice(0, 4)}-${d.slice(4, 6)}-${d.slice(6)}`;

function external(name, field) {
  const v = field.get();
  if (field instanceof AbapDate) return /^0*$/.test(v) ? null : `/Date(${Date.parse(iso(v))})/`;      // midnight UTC
  if (field instanceof Packed) return v.toFixed(field.getDecimals());                                   // a string, never a float
  return cut(name, String(v).trimEnd());
}

/** One row with its address. set: { url, type, key } */
export function entry(set, row) {
  const fields = row.get();
  const properties = Object.fromEntries(Object.entries(fields).map(([name, field]) => [name, external(name, field)]));
  const literal = k => fields[k] instanceof AbapDate ? `datetime'${iso(fields[k].get())}T00%3A00%3A00'` : `'${properties[k]}'`;
  const uri = `${set.url}(${set.key.length > 1 ? set.key.map(k => `${k}=${literal(k)}`) : literal(set.key[0])})`;
  return { __metadata: { id: uri, uri, type: set.type }, ...properties };
}

/**
 * The value of a URL or of a POST as ABAP keeps it: 2027-02-16T00:00:00 and /Date(1802736000000)/ become 20270216.
 * In a filter SAP Gateway leaves the time behind the day.
 */
export function internal(value, time = '') {
  const milliseconds = /^\/Date\((-?\d+)\)\/$/.exec(value)?.[1];
  const day = milliseconds ? new Date(+milliseconds).toISOString() : value;
  return /^\d{4}-\d\d-\d\dT[\d:.]+Z?$/.test(day) ? day.slice(0, 10).replaceAll('-', '') + time : value.replaceAll("''", "'");
}
