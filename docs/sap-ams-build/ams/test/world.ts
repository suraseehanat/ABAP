// A fresh AMS for a test: its own database inside the
// program, the sample company, and a server on a free port.
import { mkdtempSync } from 'node:fs';
import type { AddressInfo } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setNow } from '../server/clock.ts';
import { migrate, openDb, type Db } from '../server/db.ts';
import { createServer, type Route } from '../server/http.ts';
import { routes as auth } from '../server/routes/auth.ts';
import { PASSWORD, seed } from '../story/seed.ts';

process.env.AMS_FILES = mkdtempSync(join(tmpdir(), 'ams-files-'));
/** The beginning of a photo and of a PDF. More does not have to be there for AMS to take them. */
export const PHOTO = Buffer.from('ffd8ffe0', 'hex'), PDF = Buffer.from('%PDF-1.7');

/** The sample company at 2027-01-11 08:00, or at another
 *  moment. Needs the routes of the modules under test. */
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
  // The check of a password is slow on purpose (server/auth.ts),
  // so everybody logs on once, and again when his shift is over
  const cookies = new Map<string, string>();
  const as = async (userId: string) => {
    let cookie = cookies.get(userId) ?? '';
    const call = async (method: string, path: string, body?: unknown, type = 'application/json'): Promise<Answer> => {
      const res = await fetch(url + '/api' + path, {
        method, headers: { 'x-ams': '1', cookie, ...(method === 'POST' ? { 'content-type': type } : {}) },
        body: method === 'POST' ? (type === 'application/json' ? JSON.stringify(body ?? {}) : body as any) : undefined,
      });
      cookie ||= res.headers.get('set-cookie')?.split(';')[0] ?? '';
      const text = await res.text();
      return { status: res.status, body: text.startsWith('{') || text.startsWith('[') ? JSON.parse(text) : text };
    };
    if ((await call('GET', '/me')).status === 401) {
      cookie = '';
      await call('POST', '/login', { userId, password: PASSWORD });
      cookies.set(userId, cookie);
    }
    return { get: (p: string) => call('GET', p), post: (p: string, b?: unknown, t?: string) => call('POST', p, b, t) };
  };
  return { db, url, as, stop: async () => { server.closeAllConnections(); server.close(); await db.close(); } };
}
export interface Answer { status: number; body: any }
