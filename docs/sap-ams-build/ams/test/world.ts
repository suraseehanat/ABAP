// A fresh AMS for a test: its own database inside the program, the sample company, and a server on a free port.
import { mkdtempSync } from 'node:fs';
import type { AddressInfo } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { cookieFor, login, logout } from '../server/auth.ts';
import { setNow } from '../server/clock.ts';
import { migrate, openDb, type Db } from '../server/db.ts';
import { AppError, createServer, type Route } from '../server/http.ts';
import { PASSWORD, seed } from '../story/seed.ts';

process.env.AMS_FILES = mkdtempSync(join(tmpdir(), 'ams-files-'));
const auth: Route[] = [
  { method: 'POST', path: '/api/login', who: 'public', run: async c => {
    const token = await login(c.db, c.body.userId, c.body.password);
    if (!token) throw new AppError(401, 'login_failed');
    c.res.setHeader('set-cookie', cookieFor(token));
  } },
  { method: 'POST', path: '/api/logout', who: 'login', run: async c => { await logout(c.db, c.req); } },
];

/** The sample company at 2027-01-11 08:00, or at another moment. Needs the routes of the modules under test. */
export async function world(routes: Route[] = [], at = '2027-01-11T08:00:00+07:00'): Promise<{
  db: Db; url: string; stop: () => Promise<void>;
  as: (userId: string) => Promise<{ get: (path: string) => Promise<Answer>; post: (path: string, body?: unknown, type?: string) => Promise<Answer> }>;
}> {
  const db = await openDb(process.env.TEST_DATABASE_URL);
  if (process.env.TEST_DATABASE_URL) await db.q('drop schema public cascade').then(() => db.q('create schema public'));
  await migrate(db);
  setNow('2027-01-11T08:00:00+07:00');
  await seed(db);
  setNow(at);
  const server = createServer(db, [...auth, ...routes]);
  await new Promise<void>(ok => server.listen(0, '127.0.0.1', ok));
  const url = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
  const as = async (userId: string) => {
    let cookie = '';
    const call = async (method: string, path: string, body?: unknown, type = 'application/json'): Promise<Answer> => {
      const res = await fetch(url + '/api' + path, {
        method, headers: { 'x-ams': '1', cookie, ...(method === 'POST' ? { 'content-type': type } : {}) },
        body: method === 'POST' ? (type === 'application/json' ? JSON.stringify(body ?? {}) : body as any) : undefined,
      });
      cookie ||= res.headers.get('set-cookie')?.split(';')[0] ?? '';
      const text = await res.text();
      return { status: res.status, body: text.startsWith('{') || text.startsWith('[') ? JSON.parse(text) : text };
    };
    await call('POST', '/login', { userId, password: PASSWORD });
    return { get: (p: string) => call('GET', p), post: (p: string, b?: unknown, t?: string) => call('POST', p, b, t) };
  };
  return { db, url, as, stop: async () => { server.closeAllConnections(); server.close(); await db.close(); } };
}
export interface Answer { status: number; body: any }
