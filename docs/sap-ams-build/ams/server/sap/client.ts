// Talks HTTP with SAP Gateway: login, time limits, pages,
// the token for writing. It knows nothing about assets.
import { readFileSync } from 'node:fs';
import http, { type OutgoingHttpHeaders } from 'node:http';
import https from 'node:https';
import { SapError, sortError } from './error.ts';

export interface System { url: string; client?: string; user?: string; password?: string; cert?: Buffer; key?: Buffer }
export const urlFromEnv = () => process.env.SAP_URL || 'http://localhost:8000';
/** With a certificate there is no password that somebody could guess wrong until SAP locks the user. */
export function systemFromEnv(): System {
  const { SAP_CLIENT: client, SAP_CERT, SAP_KEY, SAP_USER, SAP_PASSWORD } = process.env;
  const url = urlFromEnv();
  if (SAP_CERT && SAP_KEY)
    return { url, client, cert: file('SAP_CERT', SAP_CERT), key: file('SAP_KEY', SAP_KEY) };
  if (SAP_CERT || SAP_KEY)
    throw new SapError('login', 'SAP_CERT and SAP_KEY belong together, only one of them is set');
  // a real SAP would count the password of the simulated one as a wrong logon
  const password = SAP_PASSWORD || (ON_THIS_COMPUTER.test(url) ? 'demo' : '');
  if (!password) throw new SapError('login', 'SAP_PASSWORD is missing, so AMS did not ask SAP');
  return { url, client, user: SAP_USER || 'AMSRFC01', password };
}
export const ON_THIS_COMPUTER = /^https?:\/\/(localhost|127\.0\.0\.1|\[::1\])(:|\/|$)/i;
/** unreachable: the file may be there again at the next question, without a restart. */
function file(name: string, path: string): Buffer {
  try { return readFileSync(path); }
  catch (e: any) { throw new SapError('unreachable', `${name}: ${e.message}`); }
}

interface Question { method?: 'GET' | 'POST'; headers?: OutgoingHttpHeaders; body?: string; seconds?: number }

/** settings is asked before every call, so a renewed certificate is used without a restart. */
export function connect(settings: () => System) {
  // the session in SAP; the token below is good for this session only
  const cookies = new Map<string, string>();
  let token = '', loginRefused = false;

  /** Wrong settings are thrown before there is a request, so
   *  they never look like a SAP that does not answer. */
  const send = (path: string, question: Question) => request(settings(), path, question);
  async function request(system: System, path: string, question: Question) {
    const { url: base, client, user, password, cert, key } = system, url = new URL(path, base);
    const { method = 'GET', headers, body, seconds = 60 } = question;
    const out = (url.protocol === 'https:' ? https : http).request(url, {
      method, cert, key, auth: user && `${user}:${password}`, signal: AbortSignal.timeout(seconds * 1000),
      headers: {
        accept: 'application/json', 'accept-language': 'en', ...(client && { 'sap-client': client }),
        ...(cookies.size && { cookie: [...cookies].map(pair => pair.join('=')).join('; ') }), ...headers,
      },
    });
    const res = await new Promise<http.IncomingMessage>((ok, no) =>
      out.on('response', ok).on('error', no).end(body));
    let text = '';
    for await (const part of res.setEncoding('utf8')) text += part;
    for (const c of res.headers['set-cookie'] ?? []) cookies.set(...c.split(';')[0].split(/=(.*)/s, 2) as [string, string]);
    return { status: res.statusCode!, headers: res.headers, body: parse(text) };
  }

  /** One question to SAP. Everything that goes wrong leaves as a SapError. */
  async function ask(path: string, question: Question = {}) {
    if (loginRefused) throw new SapError('login', 'stopped after a refused login, repair it and start AMS again');
    const answer = await send(path, question)
      .catch(e => { throw new SapError('unreachable', `${e.code ?? ''} ${e.message}`.trim()); });
    if (answer.status === 401) loginRefused = true;   // a few more attempts would lock the user in SAP
    // SAP does not know our token any more
    if (/^required$/i.test(String(answer.headers['x-csrf-token']))) token = '';
    if (answer.status >= 300) throw sortError(question.method ?? 'GET', answer.status, answer.body);
    if (answer.body === undefined) throw new SapError('unreachable', 'only a part of the answer arrived');
    return answer;
  }
  /** Reading twice does no harm, so a lost answer is asked for once more. */
  const askTwice = (path: string, question?: Question) => ask(path, question).catch(e => {
    if (e.kind !== 'unreachable') throw e;
    return ask(path, question);
  });

  async function read(path: string, seconds?: number): Promise<any> {
    const { body } = await askTwice(path, { seconds });
    // for example with the page for a login
    if (!body?.d) throw new SapError('service', 'SAP answered without data');
    return body.d;
  }
  /** All pages of a list. It gives back every row or an error, never a part. */
  async function readList(path: string): Promise<any[]> {
    const rows: any[] = [], asked = new Set<string>();
    for (let next = path; next;) {
      if (asked.has(next)) throw new SapError('service', `SAP repeats the page ${next}`);
      asked.add(next);
      const page = await read(next);
      if (!Array.isArray(page.results)) throw new SapError('service', 'SAP answered without a list');
      rows.push(...page.results);
      next = page.__next ? pathOf(page.__next) : '';
    }
    return rows;
  }

  /** Asked for once only: with a SAP that hangs every question costs a minute, and
   *  the message goes again in the next round anyway (server/jobs/sender.ts). */
  const newToken = async (service: string) => {
    const { headers } = await ask(`${service}/`, { headers: { 'x-csrf-token': 'Fetch' } });
    return String(headers['x-csrf-token'] ?? '');
  };

  async function write(service: string, set: string, entity: object): Promise<any> {
    const post = async () => {
      const headers = { 'content-type': 'application/json', 'x-csrf-token': token };
      return (await ask(`${service}/${set}`, { method: 'POST', headers, body: JSON.stringify(entity) })).body?.d;
    };
    token ||= await newToken(service);
    return post().catch(async e => {
      // SAP has seen the change: only the caller may decide to send it again
      if (token) throw e;
      token = await newToken(service);
      return post();
    });
  }
  return { read, readList, write };
}

/** null: a page of HTML, for example for a login. undefined: JSON that was cut off on the way. */
const parse = (text: string) => { try { return JSON.parse(text); } catch { return text.startsWith('<') ? null : undefined; } };
/** SAP writes the name it knows itself by into __next. Only the
 *  path counts: the password goes to our address and no other. */
const pathOf = (link: string) => {
  const { pathname, search } = new URL(link, 'http://sap');
  return pathname + search;
};
