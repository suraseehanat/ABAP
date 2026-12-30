// Runs before the transpiled ABAP: an in-memory database with the tables of abap/sim, filled up to the day in SAP_DAY.
import { SQLiteDatabaseClient } from '@abaplint/database-sqlite';
import { goTo } from './sim/calendar.mjs';

// The unit tests (output/index.mjs) look back on the whole year, the simulated SAP starts on the day AMS goes live.
const day = process.env.SAP_DAY || (process.argv[1]?.endsWith('index.mjs') ? '2028-01-31' : '2027-01-11');

export async function setup(abap, schemas, insert) {
  const db = new SQLiteDatabaseClient();
  abap.context.databaseConnections.DEFAULT = db;
  await db.connect();
  await db.execute(schemas.sqlite);
  await db.execute(insert);
  await goTo(day.replaceAll('-', ''));
}
