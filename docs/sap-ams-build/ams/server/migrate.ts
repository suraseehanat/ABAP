// Brings the database of the company up to date before a new
// version of AMS starts. It runs as ams_owner, who owns the tables:
//   DATABASE_URL=postgres://ams_owner@db.example.com/ams npm run migrate
import { migrate, openDb } from './db.ts';

if (!process.env.DATABASE_URL) throw new Error('DATABASE_URL is missing: which database?');
const db = await openDb();
await migrate(db);
await db.close();
console.log('The database is up to date. Run ops/roles.sql now, new tables have no rights yet.');
