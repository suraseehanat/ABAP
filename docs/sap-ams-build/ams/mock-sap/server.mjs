// Stands in for SAP Gateway while you have no SAP system. The answers come from the ABAP of the book (abap/src),
// run as JavaScript on cut down SAP tables with the data of the sample company. Run "npm run abap:build" first.
import { readFileSync } from 'node:fs';
import http from 'node:http';
import https from 'node:https';
import { abap, oneAtATime } from './abap.mjs';
import { checkService, control, state } from './controls.mjs';
import { GatewayError, NoAnswer } from './errors.mjs';
import { answer, ROOT } from './gateway.mjs';
import { csrf, login } from './login.mjs';

const env = process.env, tls = env.SAP_CA && env.SAP_TLS_KEY && env.SAP_TLS_CERT;
abap.Classes.ZCL_AMS_ASSET_READER.page_size.set(+(env.SAP_PAGE || 10));       // small: every reader has to follow __next

async function handle(req, res) {
  const host = `${tls ? 'https' : 'http'}://${req.headers.host}`, url = new URL(req.url, host), body = await text(req);
  if (req.method === 'POST' && url.pathname.startsWith('/sim/')) {
    const result = await oneAtATime(() => control(url.pathname.slice(5), body));
    return send(res, 200, 'application/json', JSON.stringify(result));
  }
  if (state.down) throw new NoAnswer();
  login(req);
  checkService(url.pathname.slice(ROOT.length).split('/')[0]);
  const headers = csrf(req);
  const a = await oneAtATime(() => answer({ method: req.method, url, body, host }));
  if (a.type.includes('json') && url.searchParams.get('$format') !== 'json' && !/json/.test(req.headers.accept ?? ''))
    return send(res, a.status, 'application/atom+xml', '<feed>SAP answers in XML. Ask with $format=json.</feed>', headers);
  send(res, a.status, a.type, a.body, headers);
}
async function text(req) {
  let all = '';
  for await (const chunk of req.setEncoding('utf8')) all += chunk;
  return all;
}
const send = (res, status, type, body, headers) => res.writeHead(status, { 'content-type': type, ...headers }).end(body);

async function listener(req, res) {
  try {
    await handle(req, res);
  } catch (e) {
    if (e instanceof NoAnswer) return req.socket.destroy();
    if (!(e instanceof GatewayError)) console.error(e);
    const { status = 500, code = 'ZAMS/999', message, headers } = e instanceof GatewayError ? e : { message: 'Internal error' };
    if (!code) return send(res, status, 'text/plain', message, headers);
    send(res, status, 'application/json', JSON.stringify({ error: { code, message: { lang: 'en', value: message } } }), headers);
  }
}

const certificates = () => ({
  ca: readFileSync(env.SAP_CA), key: readFileSync(env.SAP_TLS_KEY), cert: readFileSync(env.SAP_TLS_CERT),
  requestCert: true, rejectUnauthorized: false,       // without a certificate the password is asked for
});
const server = tls ? https.createServer(certificates(), listener) : http.createServer(listener);
server.listen(+(env.SAP_PORT || 8000), env.HOST || '127.0.0.1', () => console.log(`simulated SAP on ${server.address().port}`));
