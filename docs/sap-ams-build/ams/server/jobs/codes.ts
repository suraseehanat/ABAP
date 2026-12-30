// Plants, locations and cost centers come from SAP. The tables are small, so they are read whole and compared.
// A new code waits until the administrator opens it. A code that disappears is closed and stays: old moves still name it.
import { now } from '../clock.ts';
import { audit, type Db } from '../db.ts';
import { AppError } from '../http.ts';
import { sap } from '../sap/index.ts';
import { closeRun, openRun, tooMany, work, type Run } from './runs.ts';

type Row = Record<string, string | null>;
interface CodeTable { name: string; key: string[]; code: string[] }     // code: what people choose, without its dates
const PLANT: CodeTable = { name: 'ams_ref_plant', key: ['plant'], code: ['plant'] };
const LOCATION: CodeTable = { name: 'ams_ref_location', key: ['plant', 'location'], code: ['plant', 'location'] };
const COST_CENTER: CodeTable = {
  name: 'ams_ref_cost_center', key: ['controlling_area', 'cost_center', 'valid_to'], code: ['controlling_area', 'cost_center'],
};
const NEW = 'ใหม่ รอเปิดใช้', OPEN = 'ใช้อยู่', CLOSED = 'ปิดไม่ให้เลือก';

export const readCodes = async (db: Db) => readCodeTables(db, await openRun(db, 'codes'));

export const readCodeTables = (db: Db, run: Run) => work(db, run, async () => {
  const { plants, locations, costCenters } = await sap.codes();
  await db.tx(async t => {
    const companies = (await t.q('select company_code from ams_company')).map(c => c.company_code);
    const ours = plants.filter(p => companies.includes(p.company_code)), here = new Set(ours.map(p => p.plant));
    const lists: [CodeTable, Row[]][] = [
      [PLANT, ours], [LOCATION, locations.filter(l => here.has(l.plant))], [COST_CENTER, costCenters],
    ];
    let read = 0, changed = 0;
    for (const [table, rows] of lists) { changed += await compare(t, table, rows); read += rows.length; }
    await closeRun(t, run, read, changed);
  });
});

/** Brings one table up to date and says how many rows changed. */
async function compare(t: Db, table: CodeTable, rows: Row[]): Promise<number> {
  const keyOf = by(table.key), codeOf = by(table.code);
  const before = await t.q<Row>(`select * from ${table.name} for update`), here = new Set(rows.map(keyOf));
  const gone = before.filter(r => r.status !== CLOSED && !here.has(keyOf(r)));
  if (!rows.length || tooMany(gone.length, before.length)) throw new AppError(409, 'sync_incomplete', table.name);

  const known = new Map(before.map(r => [keyOf(r), r])), open = new Set(before.filter(r => r.status === OPEN).map(codeOf));
  let changed = 0;
  for (const row of rows) {
    const old = known.get(keyOf(row));
    // a cost center that goes on under the same number in a new period needs nobody to open it again
    if (!old) await add(t, table, { ...row, status: open.has(codeOf(row)) ? OPEN : NEW });
    // a code that is back after it was closed has to be opened again: somebody should ask why
    if (!old || await change(t, table, old, old.status === CLOSED ? { ...row, status: NEW } : row)) changed++;
  }
  for (const row of gone) await change(t, table, row, { status: CLOSED });
  return changed + gone.length;
}
const by = (columns: string[]) => (r: Row) => columns.map(c => r[c]).join(' ');
const add = (t: Db, { name }: CodeTable, row: Row) =>
  t.q(`insert into ${name} select * from jsonb_populate_record(null::${name}, $1::jsonb)`, [JSON.stringify(row)]);

/** Writes the columns that differ, each with a line in the audit trail. Gives back whether there were any. */
async function change(t: Db, { name, key }: CodeTable, old: Row, to: Row): Promise<boolean> {
  const columns = Object.keys(to).filter(c => old[c] !== to[c]);
  const where = key.map((k, i) => `${k} = $${i + 2}`).join(' and ');
  for (const c of columns) {
    await t.q(`update ${name} set ${c} = $1 where ${where}`, [to[c], ...key.map(k => old[k])]);
    await audit(t, name, by(key)(old), c, old[c], to[c], 'SAP', now());
  }
  return columns.length > 0;
}
