// Runs before the transpiled ABAP: an in-memory database, filled by zcl_sim_documents.
import { SQLiteDatabaseClient } from '@abaplint/database-sqlite';

export async function setup(abap, schemas, insert) {
  const db = new SQLiteDatabaseClient();
  abap.context.databaseConnections.DEFAULT = db;
  await db.connect();
  await db.execute(schemas.sqlite);
  if (insert?.length) await db.execute(insert);
}
