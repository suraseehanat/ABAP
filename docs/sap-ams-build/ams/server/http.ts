// A small router: every module lists its routes, and every route says who may call it.
import http from 'node:http';
import { readFile } from 'node:fs/promises';
import { extname, join, normalize, sep } from 'node:path';
import type { Role, User } from '../shared/types.ts';
import { userOf } from './auth.ts';
import { now } from './clock.ts';
import type { Db } from './db.ts';

export interface Ctx {
  db: Db; user: User;
  params: Record<string, string>; query: URLSearchParams; body: any;
  req: http.IncomingMessage; res: http.ServerResponse;
}
export interface Route {
  method: 'GET' | 'POST'; path: string;
  who: Role[] | 'login' | 'public';                 // 'login' = everybody who is logged on, the handler checks the rest
  run: (c: Ctx) => Promise<unknown>;
}
/** An answer the user can act on. The code is translated on the screen (shared/messages.ts). */
export class AppError extends Error {
  status: number; code: string; detail?: unknown;
  constructor(status: number, code: string, detail?: unknown) {
    super(code);
    this.status = status; this.code = code; this.detail = detail;
  }
}
export function need(ok: unknown, status: number, code: string, detail?: unknown): void {
  if (!ok) throw new AppError(status, code, detail);
}

const WEB = process.env.AMS_DIST ?? join(import.meta.dirname, '../dist');
const TYPE: Record<string, string> = {
  '.html': 'text/html; charset=utf-8', '.js': 'text/javascript', '.css': 'text/css', '.woff2': 'font/woff2',
  '.svg': 'image/svg+xml', '.png': 'image/png', '.json': 'application/json', '.webmanifest': 'application/manifest+json',
};
// only for whoever installs AMS: with the pages missing there is no screen that could say it
const NOT_BUILT = 'ยังไม่ได้สร้างหน้าจอของ AMS รัน npm run build ในโฟลเดอร์ ams แล้วโหลดหน้านี้ใหม่';
const LIMIT = 12_000_000;                            // a photo of a phone, already made smaller

async function readBody(req: http.IncomingMessage) {
  const parts: Buffer[] = [];
  let size = 0;
  for await (const p of req) { size += p.length; need(size <= LIMIT, 413, 'too_big'); parts.push(p as Buffer); }
  const raw = Buffer.concat(parts);
  if (!raw.length) return {};
  if (!req.headers['content-type']?.startsWith('application/json')) return raw;
  const body = parse(raw.toString('utf8'));
  need(body && typeof body === 'object', 400, 'bad_json');
  return body;
}
const parse = (text: string) => { try { return JSON.parse(text); } catch { return null; } };

/** The date of an answer is the clock of AMS, which stands in 2027 while a story is played. */
export const json = (res: http.ServerResponse, status: number, body: unknown) => {
  res.writeHead(status, {
    'content-type': 'application/json; charset=utf-8', 'cache-control': 'no-store', date: now().toUTCString(),
  });
  res.end(JSON.stringify(body));
};

export function createServer(db: Db, routes: Route[]) {
  // /api/items/:id becomes /^\/api\/items\/(?<id>[^/]+)$/
  const table = routes.map(r => ({ ...r, re: new RegExp(`^${r.path.replace(/:(\w+)/g, '(?<$1>[^/]+)')}$`) }));

  async function handle(req: http.IncomingMessage, res: http.ServerResponse) {
    const [rawPath, rawQuery = ''] = (req.url ?? '/').split('?');
    const path = decodeURIComponent(rawPath);
    if (!path.startsWith('/api/')) return file(path, res);

    const hit = table.find(r => r.method === req.method && r.re.test(path));
    need(hit, 404, 'no_such_address');
    // a form on another web site can send a cookie, but not this header
    if (req.method === 'POST') need(req.headers['x-ams'] === '1', 403, 'wrong_origin');
    const user = await userOf(db, req);
    if (hit!.who !== 'public') need(user, 401, 'login_needed');
    if (Array.isArray(hit!.who)) need(user!.roles.some(r => (hit!.who as Role[]).includes(r.role)), 403, 'no_right');
    const out = await hit!.run({
      db, user: user!, req, res, query: new URLSearchParams(rawQuery),
      params: { ...hit!.re.exec(path)!.groups }, body: req.method === 'POST' ? await readBody(req) : {},
    });
    if (!res.headersSent) json(res, 200, out ?? {});
  }

  async function file(path: string, res: http.ServerResponse) {
    const name = normalize(join(WEB, extname(path) ? path : 'index.html'));
    need(name.startsWith(WEB + sep), 404, 'no_such_address');
    const body = await readFile(name).catch(() => null);
    if (!body && name === join(WEB, 'index.html'))
      return res.writeHead(503, { 'content-type': 'text/plain; charset=utf-8' }).end(NOT_BUILT);
    need(body, 404, 'no_such_address');
    res.writeHead(200, {
      'content-type': TYPE[extname(name)] ?? 'application/octet-stream',
      // the name of a file in assets changes with its content
      'cache-control': name.includes(`${sep}assets${sep}`) ? 'max-age=31536000, immutable' : 'no-cache',
    });
    res.end(body);
  }

  // one bad request must not stop the server
  return http.createServer((req, res) => handle(req, res).catch(e => {
    if (res.headersSent) return res.destroy();
    if (e instanceof AppError) return json(res, e.status, { error: e.code, detail: e.detail });
    if (e instanceof URIError) return json(res, 400, { error: 'bad_address' });
    console.error(e);
    // class 22 of PostgreSQL: a value it cannot read or keep. The question was wrong, not the server
    if (String(e.code).startsWith('22')) return json(res, 400, { error: 'bad_value' });
    json(res, 500, { error: 'server' });
  }));
}
