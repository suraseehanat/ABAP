// Starts AMS. Each module brings its own routes and jobs; this file only puts them together.
import { cookieFor, login, logout } from './auth.ts';
import { migrate, openDb } from './db.ts';
import { AppError, createServer, type Route } from './http.ts';

const auth: Route[] = [
  { method: 'POST', path: '/api/login', who: 'public', run: async c => {
    const token = await login(c.db, String(c.body.userId ?? ''), String(c.body.password ?? ''));
    if (!token) throw new AppError(401, 'login_failed');
    c.res.setHeader('set-cookie', cookieFor(token));
  } },
  { method: 'POST', path: '/api/logout', who: 'login', run: async c => { await logout(c.db, c.req); c.res.setHeader('set-cookie', cookieFor('')); } },
  { method: 'GET', path: '/api/me', who: 'login', run: async c => c.user },
];

const MODULES = ['items', 'requests', 'labels', 'count', 'sync', 'codes', 'values', 'outbox', 'conflicts'];
const routes = [...auth];
for (const m of MODULES) {
  const mod = await import(`./routes/${m}.ts`).catch(e => { if (e.code !== 'ERR_MODULE_NOT_FOUND') throw e; });
  if (mod) routes.push(...mod.routes);
}

const db = await openDb();
await migrate(db);
if (process.env.AMS_SCENE) {                          // sample data of the book
  const { play } = await import('../story/scenes.ts');
  await play(db, process.env.AMS_SCENE).catch(e => { console.error(e.message); process.exit(1); });
}
if (process.env.AMS_JOBS === '1') (await import('./jobs/scheduler.ts')).start(db);

const port = +(process.env.PORT ?? 8080);
createServer(db, routes).listen(port, process.env.HOST ?? '127.0.0.1', () => console.log('AMS on', port));
