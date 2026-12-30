// PostgreSQL. With DATABASE_URL the server of the company, without it a PostgreSQL that runs inside this program (PGlite).
import { readdir, readFile } from 'node:fs/promises';
import { join } from 'node:path';

type Row = Record<string, any>;
export interface Db {
  /** All rows of one statement. */
  q<T = Row>(sql: string, params?: unknown[]): Promise<T[]>;
  /** The first row, or undefined. */
  one<T = Row>(sql: string, params?: unknown[]): Promise<T | undefined>;
  /** Everything in fn is stored together or not at all. */
  tx<T>(fn: (db: Db) => Promise<T>): Promise<T>;
  close(): Promise<void>;
}

// dates stay text (2027-02-15), times become ISO text, amounts stay text so that no satang is lost
const PARSE: Record<number, (v: string) => unknown> = {
  1082: v => v, 1184: v => new Date(v).toISOString(), 1700: v => v, 20: Number,
};

const wrap = (run: (sql: string, params: unknown[]) => Promise<{ rows: any[] }>, rest: Pick<Db, 'tx' | 'close'>): Db => ({
  q: async (sql, params = []) => (await run(sql, params)).rows,
  one: async (sql, params = []) => (await run(sql, params)).rows[0],
  ...rest,
});
const nested = (run: Parameters<typeof wrap>[0]): Db => {
  const db: Db = wrap(run, { tx: fn => fn(db), close: async () => { } });   // a tx inside a tx joins it
  return db;
};

export async function openDb(url = process.env.DATABASE_URL, dataDir = process.env.AMS_DATA): Promise<Db> {
  if (url) {
    const pg = (await import('pg')).default;
    for (const [oid, parse] of Object.entries(PARSE)) pg.types.setTypeParser(+oid, parse as (v: string) => any);
    const pool = new pg.Pool({ connectionString: url });
    return wrap((s, p) => pool.query(s, p as any[]), {
      close: () => pool.end(),
      tx: async fn => {
        const c = await pool.connect();
        try {
          await c.query('begin');
          const out = await fn(nested((s, p) => c.query(s, p as any[])));
          await c.query('commit');
          return out;
        } catch (e) {
          await c.query('rollback');
          throw e;
        } finally { c.release(); }
      },
    });
  }
  const { PGlite } = await import('@electric-sql/pglite');
  const { btree_gist } = await import('@electric-sql/pglite/contrib/btree_gist');
  const lite = await PGlite.create({ dataDir, extensions: { btree_gist }, parsers: PARSE as any });
  return wrap((s, p) => lite.query(s, p), {
    close: () => lite.close(),
    tx: fn => lite.transaction(t => fn(nested((s, p) => t.query(s, p)))) as Promise<any>,
  });
}

/** Runs the scripts in db/ that this database has not seen yet, in the order of their names. When there are none, nothing is
 *  written: in production AMS logs on with a user who may not change tables (ops/roles.sql). */
export async function migrate(db: Db, dir = join(import.meta.dirname, '../db')) {
  if (!(await db.one(`select to_regclass('ams_migration') as found`))!.found)
    await db.q('create table ams_migration (name varchar(60) primary key, applied_at timestamptz not null default now())');
  const done = new Set((await db.q<{ name: string }>('select name from ams_migration')).map(r => r.name));
  for (const name of (await readdir(dir)).filter(f => f.endsWith('.sql')).sort()) {
    if (done.has(name)) continue;
    const sql = await readFile(join(dir, name), 'utf8');
    await db.tx(async t => {
      for (const statement of split(sql)) await t.q(statement);
      await t.q('insert into ams_migration (name) values ($1)', [name]);
    });
  }
}
/** Splits a script at the semicolons that end a statement; a function body between $$ stays whole. */
const split = (sql: string) => (sql.match(/(?:\$\$[\s\S]*?\$\$|--[^\n]*|'[^']*'|[^;])+/g) ?? [])
  .filter(s => s.replace(/--[^\n]*/g, '').trim());

/** Writes one change of a field into the audit trail. */
export const audit = (db: Db, table: string, key: string, field: string, from: unknown, to: unknown, by: string, at: Date) =>
  db.q('insert into ams_audit values ($1, $2, $3, $4, $5, $6, $7)',
    [table, key, field, from == null ? null : String(from), to == null ? null : String(to), by, at.toISOString()]);
