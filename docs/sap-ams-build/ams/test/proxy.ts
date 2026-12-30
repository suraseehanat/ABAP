// A proxy between AMS and the simulated SAP. A test says what
// it does to an answer: slow, lost, cut in half, exchanged.
import http from 'node:http';
import type { AddressInfo } from 'node:net';

export interface Answer { status: number; type: string; headers?: Record<string, string>; body: string }
export interface Asked { method: string; url: string; body: string }
/** pass gives the answer of SAP. An answer of null cuts the line. */
type Middle = (asked: Asked, pass: () => Promise<Answer>) => Promise<Answer | null>;

export async function proxyTo(sapUrl: string) {
  const straight: Middle = (_, pass) => pass(), proxy = { url: '', middle: straight, stop: () => { }, straight };
  const server = http.createServer(async (req, res) => {
    let body = '';
    for await (const part of req) body += part;
    const { host, connection, 'content-length': length, ...headers } = req.headers as Record<string, string>;
    const pass = async (): Promise<Answer> => {
      const r = await fetch(sapUrl + req.url, { method: req.method, headers, body: req.method === 'POST' ? body : undefined });
      const more: Record<string, string> = {}, cookie = r.headers.get('set-cookie'), token = r.headers.get('x-csrf-token');
      if (cookie) more['set-cookie'] = cookie;
      if (token) more['x-csrf-token'] = token;
      return { status: r.status, type: r.headers.get('content-type') ?? '', headers: more, body: await r.text() };
    };
    const answer = await proxy.middle({ method: req.method!, url: decodeURIComponent(req.url!), body }, pass);
    if (!answer) return res.destroy();
    res.writeHead(answer.status, { 'content-type': answer.type, ...answer.headers }).end(answer.body);
  });
  await new Promise<void>(ok => server.listen(0, '127.0.0.1', ok));
  proxy.url = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
  proxy.stop = () => { server.closeAllConnections(); server.close(); };
  return proxy;
}
