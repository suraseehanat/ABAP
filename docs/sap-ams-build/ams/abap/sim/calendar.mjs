// The simulated SAP lives by a calendar: what the company did in 2027 (company.json) appears on its day.
import { readFileSync } from 'node:fs';

const { columns, changes } = JSON.parse(readFileSync(new URL('company.json', import.meta.url), 'utf8'));
const db = () => globalThis.abap.context.databaseConnections.DEFAULT;
const quote = v => v === null ? 'NULL' : typeof v === 'number' ? v : `'${String(v).replaceAll("'", "''")}'`;
let next = 0;
/** The day it is in the simulated SAP, as 20270111. */
export let today = '';

/** Lets everything happen up to this day. What AMS or a person has written in the meantime stays. */
export async function goTo(day) {
  if (day < today) throw new Error(`The calendar of the simulated SAP only moves forward, it is ${today} already`);
  for (; next < changes.length && changes[next].day <= day; next++) {
    const { table, row, ...change } = changes[next];
    if (table) await put(table, Object.fromEntries(columns[table].map((name, i) => [name, row[i]])));
    else await changeAsset(change);
  }
  today = day;
}

/** The first morning once more: whatever AMS and people have written since then is gone. */
export async function startAgain(day) {
  for (const table of [...Object.keys(columns), 'ZAMS_MESSAGE', 'ZAMS_SIM_LOCK', 'ZAMS_SIM_CLOSED', 'T093B'])
    await db().execute(`DELETE FROM "${table.toLowerCase()}"`);
  next = 0;
  today = '';
  await goTo(day);
}

/** Adds a row, or replaces the row with the same key. Every column has to be there. */
export async function put(table, row) {
  const names = Object.keys(row).map(c => `"${c}"`), values = Object.values(row).map(quote);
  await db().execute(`INSERT OR REPLACE INTO "${table.toLowerCase()}" (${names}) VALUES (${values})`);
}

const IN_ANLA = {
  description: 'txt50', tag_no: 'invnr', serial_no: 'sernr', quantity: 'menge',
  first_acq_date: 'zugdt', deactivation_date: 'deakt', completeness: 'aneqs',
};
const IN_ANLZ = { cost_center: 'kostl', plant: 'werks', location: 'stort', room: 'raumn', holder_no: 'pernr' };
const pick = (fields, columnOf) =>
  Object.entries(fields).filter(([f]) => f in columnOf).map(([f, v]) => `"${columnOf[f]}" = ${quote(v)}`);

export function whereAsset(asset) {
  const [number, sub = ''] = asset.split('-');
  return `"bukrs" = '1000' AND "anln1" = '${number.padStart(12, '0')}' AND "anln2" = '${sub.padStart(4, '0')}'`;
}

/** What an accountant does in AS02: fields of ANLA are overwritten, fields of ANLZ get an interval of their own from a day on. */
export async function changeAsset({ asset, from, fields }) {
  const where = whereAsset(asset), first = from.replaceAll('-', '');
  const fixed = pick(fields, IN_ANLA), dated = pick(fields, IN_ANLZ);
  if (fixed.length + dated.length < Object.keys(fields).length)
    throw new Error(`The simulated AS02 has only ${Object.keys({ ...IN_ANLA, ...IN_ANLZ }).join(', ')}`);
  if (!(await select('anla', where)).length) throw new Error(`The simulated SAP has no asset ${asset}`);
  if (fixed.length) await db().execute(`UPDATE "anla" SET ${fixed} WHERE ${where}`);
  if (!dated.length) return;
  await split(where, first);
  await db().execute(`UPDATE "anlz" SET ${dated} WHERE ${where} AND "adatu" = '${first}'`);
}
const select = async (table, where) => (await db().select({ select: `SELECT * FROM "${table}" WHERE ${where}` })).rows;

/** Cuts the interval that covers the day in two, unless one begins on that day already. */
async function split(where, day) {
  const [old] = await select('anlz', `${where} AND "adatu" < '${day}' AND "bdatu" >= '${day}'`);
  if (!old) return;
  const before = new Date(Date.UTC(+day.slice(0, 4), +day.slice(4, 6) - 1, +day.slice(6) - 1));
  await db().execute(`UPDATE "anlz" SET "bdatu" = '${before.toISOString().slice(0, 10).replaceAll('-', '')}'
    WHERE ${where} AND "bdatu" = '${old.bdatu}'`);
  await put('ANLZ', { ...old, adatu: day });
}
