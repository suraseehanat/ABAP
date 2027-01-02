// Runs before the transpiled ABAP: an in-memory database, filled from data.mjs and chNN/data.mjs, and the function
// modules of functions.mjs and chNN/functions.mjs. $sql keeps every SELECT the ABAP sends, see "sql" in case.mjs.
import { existsSync } from 'node:fs';
import { SQLiteDatabaseClient } from '@abaplint/database-sqlite';
import { columns, INITIAL } from './abap.mjs';
import { tables as sharedTables } from './tables.mjs';
import { functions as sharedFunctions } from './functions.mjs';

const { chapter, data: dataName = 'data' } = globalThis.$case;
const load = async (file) => (existsSync(new URL(file, import.meta.url)) ? import(file) : {});
export const MANDT = '100';

export async function setup(abap, schemas) {
  const db = new SQLiteDatabaseClient();
  abap.context.databaseConnections.DEFAULT = db;
  await db.connect();
  await db.execute(schemas.sqlite);

  const tables = { ...sharedTables, ...(await load(`./ch${chapter}/tables.mjs`)).tables };
  const shared = await load('./data.mjs');
  const own = await load(`./ch${chapter}/data.mjs`);
  const wanted = own[dataName] ?? {};
  for (const source of [wanted.$alone ? {} : shared.data ?? {}, wanted]) {
    for (const [name, rows] of Object.entries(source)) {
      if (name === '$alone') continue;
      if (!tables[name]) throw new Error(`data for ${name}, but tables.mjs does not know it`);
      for (const row of rows) await db.execute(insert(name, columns(tables[name]), row));
    }
  }

  globalThis.$sql = [];
  const select = db.select.bind(db);
  db.select = async (options) => { globalThis.$sql.push(options.select); return select(options); };
  for (const functions of [sharedFunctions, (await load(`./ch${chapter}/functions.mjs`)).functions ?? {}]) Object.assign(abap.FunctionModules, functions);
}

function insert(table, fields, row) {
  const values = { MANDT, ...Object.fromEntries(Object.entries(row).map(([k, v]) => [k.toUpperCase(), v])) };
  for (const key of Object.keys(values)) if (!fields.some((f) => f.name === key)) throw new Error(`${table} has no field ${key} in tables.mjs`);
  const list = fields.map(({ name, kind, length, decimals }) => {
    const value = values[name] ?? INITIAL(kind, length);
    if (typeof value === 'number' && ['CURR', 'QUAN', 'DEC', 'INT4'].includes(kind)) return decimals ? value.toFixed(decimals) : String(value);
    if (String(value).length > length) throw new Error(`${table}-${name}: "${value}" is longer than ${length}`);
    const text = kind === 'NUMC' ? String(value).padStart(length, '0') : String(value);
    return `'${text.replaceAll("'", "''")}'`;
  });
  return `INSERT INTO '${table.toLowerCase()}' (${fields.map((f) => `'${f.name.toLowerCase()}'`).join(',')}) VALUES (${list.join(',')});`;
}
