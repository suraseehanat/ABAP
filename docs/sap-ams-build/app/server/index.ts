import http from 'node:http';
import { readFile } from 'node:fs/promises';
import { extname, join, normalize, sep } from 'node:path';
import { tagFromScan } from '../shared/tag.ts';
import { readAsset, SapError, today } from './sap.ts';
import { findById, findByTag } from './store.ts';

const WEB = join(import.meta.dirname, '../dist');
const TYPE: Record<string, string> = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript', '.css': 'text/css', '.woff2': 'font/woff2', '.svg': 'image/svg+xml' };
const clock = () => process.env.AMS_NOW ? new Date(process.env.AMS_NOW) : new Date();   // AMS_NOW fixes the day of the story

const json = (res: http.ServerResponse, status: number, body: unknown) => {
  res.writeHead(status, { 'content-type': 'application/json; charset=utf-8', 'cache-control': 'no-store' });
  res.end(JSON.stringify(body));
};

async function handle(req: http.IncomingMessage, res: http.ServerResponse) {
  const path = decodeURIComponent((req.url ?? '/').split('?')[0]);
  let m: RegExpExecArray | null;

  if (req.method === 'GET' && (m = /^\/api\/tags\/([^/]+)$/.exec(path))) {
    const tag = tagFromScan(m[1]);
    const machine = tag && findByTag(tag);
    return machine ? json(res, 200, machine) : json(res, 404, { error: 'tag_unknown' });
  }

  if (req.method === 'POST' && (m = /^\/api\/items\/([^/]+)\/refresh$/.exec(path))) {
    const machine = findById(m[1]);
    if (!machine?.sap) return json(res, 404, { error: 'no_sap_number' });
    try {
      const now = clock();
      const fresh = await readAsset(machine.sap, today(now));
      machine.sap = { ...fresh, readAt: now.toISOString() };
      return json(res, 200, machine);
    } catch (e) {
      if (!(e instanceof SapError)) throw e;
      console.error(machine.itemId, e.kind, e.message);     // the operator needs the text of SAP, the user does not
      return json(res, 502, { error: `sap_${e.kind}` });   // the copy stays as it was
    }
  }

  const file = normalize(join(WEB, extname(path) ? path : 'index.html'));
  if (!file.startsWith(WEB + sep)) return json(res, 404, { error: 'not_found' });
  const body = await readFile(file).catch(() => null);
  if (!body) return json(res, 404, { error: 'not_found' });
  res.writeHead(200, { 'content-type': TYPE[extname(file)] ?? 'application/octet-stream' });
  res.end(body);
}

const server = http.createServer((req, res) => handle(req, res).catch(e => {   // one bad request must not stop the server
  if (!(e instanceof URIError)) console.error(e);
  if (!res.headersSent) json(res, e instanceof URIError ? 400 : 500, { error: 'server' });
}));
server.listen(+(process.env.PORT ?? 8080), process.env.HOST ?? '127.0.0.1', () => console.log('AMS on', process.env.PORT ?? 8080));
