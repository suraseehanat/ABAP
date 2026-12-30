// Starts AMS: the database, the sample data when a scene
// is asked for, the jobs, and the server for the pages.
import { migrate, openDb } from './db.ts';
import { createServer } from './http.ts';
import { start } from './jobs/scheduler.ts';
import { routes } from './routes/index.ts';
import { ON_THIS_COMPUTER, urlFromEnv } from './sap/client.ts';

const { AMS_SCENE: scene, AMS_JOBS: jobs, HOST: host = '127.0.0.1', PORT: port = '8080' } = process.env;

// the sample company has asset numbers that may exist in a real SAP, and its moves would be sent there
if (scene && !ON_THIS_COMPUTER.test(urlFromEnv())) {
  console.error(`AMS_SCENE plays the sample company, SAP_URL names ${urlFromEnv()}. Take one of the two away.`);
  process.exit(1);
}
const db = await openDb();
await migrate(db);
if (scene) {                                          // sample data of the book
  const { play } = await import('../story/scenes.ts');
  await play(db, scene).catch(e => { console.error(e.message); process.exit(1); });
}
if (jobs === '1') start(db);

createServer(db, routes).listen(+port, host, () => console.log(`AMS on ${port}`));
