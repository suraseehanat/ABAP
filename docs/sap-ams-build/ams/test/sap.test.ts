// The way to SAP: against the simulated SAP, and against small servers that answer in every bad way.
import assert from 'node:assert/strict';
import { execFileSync, spawn, type ChildProcess } from 'node:child_process';
import { mkdtempSync } from 'node:fs';
import http from 'node:http';
import type { AddressInfo } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { systemFromEnv } from '../server/sap/client.ts';
import { sapOn, SapError, type Change } from '../server/sap/index.ts';

const ROOT = join(import.meta.dirname, '..');
const started: ChildProcess[] = [], servers: http.Server[] = [];
const startSap = (env: Record<string, string> = {}) => new Promise<number>((ok, no) => {
  const p = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0', ...env } });
  started.push(p);
  p.stdout.on('data', d => { const port = /simulated SAP on (\d+)/.exec(String(d))?.[1]; if (port) ok(+port); });
  p.stderr.on('data', d => process.stderr.write(d));
  p.on('exit', c => no(new Error(`the simulated SAP ended with ${c}`)));
});
after(() => {
  for (const p of started) { p.removeAllListeners('exit'); p.kill(); }
  for (const s of servers) { s.closeAllConnections(); s.close(); }
});
/** A server that answers every request the way the test wants. */
async function standIn(answer: (req: http.IncomingMessage, res: http.ServerResponse, body: string) => void) {
  const server = http.createServer(async (req, res) => {
    let body = '';
    for await (const part of req) body += part;
    answer(req, res, body);
  });
  servers.push(server);
  await new Promise<void>(ok => server.listen(0, '127.0.0.1', ok));
  const url = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
  return { url, sap: sapOn(() => ({ url, client: '100', user: 'AMSRFC01', password: 'demo' })) };
}
const send = (res: http.ServerResponse, status: number, body: unknown, headers: Record<string, string> = {}) =>
  res.writeHead(status, { 'content-type': 'application/json', ...headers }).end(typeof body === 'string' ? body : JSON.stringify(body));
const refusal = (code: string, value: string) => ({ error: { code, message: { lang: 'en', value } } });
const fails = (promise: Promise<unknown>, kind: string, text: RegExp = /./) =>
  assert.rejects(promise, (e: SapError) => { assert.equal(e.kind, kind, e.message); assert.match(e.message, text); return true; });

const key = (no: string) => ({ companyCode: '1000', assetNo: no.split('-')[0].padStart(12, '0'), subNo: no.split('-')[1].padStart(4, '0') });
const at = (port: number) => sapOn(() => ({ url: `http://127.0.0.1:${port}`, user: 'AMSRFC01', password: 'demo' }));
let port: number, sap: ReturnType<typeof sapOn>;
before(async () => { port = await startSap({ SAP_PAGE: '4', SAP_DAY: '2027-02-03' }); sap = at(port); });
const sim = (what: string, body: object) => fetch(`http://127.0.0.1:${port}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) });

test('all pages of a company, in the values of AMS', async () => {
  const rows = await sap.assets('1000', '2027-01-12');
  assert.equal(rows.length, 15);
  const ups = rows.find(r => r.asset_no === '000000320017')!, chairs = rows.find(r => r.asset_no === '000000500003')!;
  assert.deepEqual([ups.sub_no, ups.asset_class, ups.cost_center, ups.orig_asset],
    ['0000', '00003200', '0000001040', '000000200015-0000']);
  assert.deepEqual([chairs.quantity, chairs.tag_no, chairs.holder_no, chairs.deactivation_date], ['50.000', null, null, null]);
  assert.deepEqual([chairs.value_date, chairs.apc, chairs.nbv, chairs.life_years], ['2027-12-31', '90000.00', '30000.00', 3]);
  assert.deepEqual(await sap.asset(key('500003-0'), '2027-01-12'), chairs, 'one asset and the list say the same');
});
test('a service that keeps the zeros gives the same values as one that cuts them', async () => {
  const whole = at(await startSap({ SAP_ZEROS: '1', SAP_DAY: '2027-02-03' }));
  assert.deepEqual(await whole.assets('1000', '2027-01-12'), await sap.assets('1000', '2027-01-12'));
  assert.deepEqual(await whole.codes(), await sap.codes());
});
test('posted values and codes', async () => {
  const rows = await sap.values('1000', '01', 2027, 1);
  assert.deepEqual([rows.length, rows.reduce((s, r) => s + Number(r.period_dep), 0)], [14, 333500]);
  const { plants, locations, costCenters } = await sap.codes();
  assert.deepEqual([plants.length, locations.length, costCenters.length], [2, 5, 4]);
  assert.deepEqual(costCenters[0], {
    controlling_area: '1000', cost_center: '0000001010', valid_to: '9999-12-31', valid_from: '2017-01-01', name: 'Production',
  });
});
test('our own reasons, a missing right and a missing service are three different things', async () => {
  await fails(sap.asset(key('299999-0'), '2027-02-03'), 'not_found');
  await fails(sap.asset(key('200012-0'), '1899-12-31'), 'no_location');
  await fails(sap.assets('9999', '2027-02-03'), 'not_found', /9999/);
  await fails(sap.asset(key('200012-0'), '2029-01-02'), 'no_plan', /000000200012-0000/);
  await sim('right', { object: 'A_S_ANLKL', asset_class: '00003200', on: false });
  await fails(sap.assets('1000', '2027-02-03'), 'no_permission', /asset class 00003200/);
  await sim('right', { object: 'A_S_ANLKL', on: true });
  await sim('right', { object: 'S_SERVICE', on: false });
  await fails(sap.codes(), 'service', /No authorization to access Service/);
  await sim('right', { object: 'S_SERVICE', on: true });
});

test('the check of a new system: eight questions, or what is wrong with it', async () => {
  const other = await startSap(), check = (env: Record<string, string> = {}) => new Promise<[number | null, string]>(ok => {
    const p = spawn('node', ['server/sap/check.ts', '1000', '200012-0', '2027-01-11'],
      { cwd: ROOT, env: { ...process.env, SAP_URL: `http://127.0.0.1:${other}`, ...env } });
    let said = '';
    p.stdout.on('data', d => { said += d; });
    p.on('exit', code => ok([code, said]));
  });
  const [code, said] = await check();
  assert.deepEqual([code, said.match(/^ok/gm)?.length], [0, 8], said);
  assert.match(said, /14 assets[\s\S]*11 assets, depreciation 297500.00/);
  const [failed, why] = await check({ SAP_PASSWORD: 'wrong' });
  assert.deepEqual([failed, why.match(/^FAIL/gm)?.length], [1, 1], 'one wrong password is enough');
  await fetch(`http://127.0.0.1:${other}/sim/right`, { method: 'POST', body: JSON.stringify({ object: 'A_S_ANLKL', asset_class: '00002000', on: false }) });
  assert.match((await check())[1], /FAIL  one asset\n      no_permission · SY 530 · No authorization for this asset/);
  assert.match(said, /as a test run: .*the BAPI was not called/, 'it promises no more than was tried');

  // wrong settings are said in the same way, before anything is asked
  const line = async (env: Record<string, string>) => (await check(env)).map(v => String(v).split('\n').slice(1).join('\n'))[1];
  const half = /^FAIL  the settings of AMS\n      login · SAP_CERT and SAP_KEY belong together/;
  assert.match(await line({ SAP_CERT: 'package.json' }), half);
  assert.match(await line({ SAP_KEY: 'package.json' }), half);
  const [stopped, noFile] = await check({ SAP_CERT: '/etc/ams/no.crt', SAP_KEY: '/etc/ams/no.key' });
  assert.match(noFile, /FAIL  the settings of AMS\n      unreachable · SAP_CERT: ENOENT.*no\.crt'\n$/);
  assert.equal(stopped, 1);
});
test('the word demo goes to the simulated SAP only', async () => {
  const at = (env: Record<string, string>) => {
    const { SAP_URL, SAP_PASSWORD, SAP_CERT, SAP_KEY } = process.env;
    Object.assign(process.env, { SAP_PASSWORD: '', SAP_CERT: '', SAP_KEY: '', ...env });
    try { return systemFromEnv(); } finally {
      for (const [name, was] of Object.entries({ SAP_URL, SAP_PASSWORD, SAP_CERT, SAP_KEY }))
        if (was === undefined) delete process.env[name]; else process.env[name] = was;
    }
  };
  const real = 'https://sap.example.com:44300';
  for (const SAP_URL of ['', 'http://localhost:8000', 'http://127.0.0.1:8031', 'https://localhost'])
    assert.equal(at({ SAP_URL }).password, 'demo', SAP_URL);
  assert.equal(at({ SAP_URL: '' }).url, 'http://localhost:8000');
  for (const SAP_URL of [real, 'http://localhost.example.com:8000'])
    assert.throws(() => at({ SAP_URL }), { kind: 'login', message: /^SAP_PASSWORD is missing/ }, SAP_URL);
  assert.equal(at({ SAP_URL: real, SAP_PASSWORD: 'x' }).password, 'x');
  assert.throws(() => at({ SAP_URL: real, SAP_PASSWORD: 'x', SAP_CERT: 'package.json' }), { kind: 'login', message: /belong together/ });
  assert.equal(at({ SAP_CERT: 'package.json', SAP_KEY: 'package.json' }).password, undefined);

  // the same words reach the row of the run, not "SAP does not answer"
  await fails(sapOn(() => at({ SAP_URL: real })).codes(), 'login', /^SAP_PASSWORD is missing/);
  const later = { missing: true };
  const renewed = sapOn(() => at(later.missing ? { SAP_CERT: 'no.crt', SAP_KEY: 'no.key' } : { SAP_URL: `http://127.0.0.1:${port}` }));
  await fails(renewed.codes(), 'unreachable', /^SAP_CERT: ENOENT/);
  later.missing = false;
  assert.equal((await renewed.codes()).plants.length, 2, 'the file is there again: no restart');
});

test('a refused login is asked once and never again', async () => {
  let asked = 0;
  const { sap } = await standIn((_, res) => { asked++; send(res, 401, 'Logon failed'); });
  await fails(sap.codes(), 'login');
  await fails(sap.codes(), 'login', /stopped/);
  await fails(sap.asset(key('200012-0'), '2027-02-03'), 'login', /stopped/);
  assert.equal(asked, 1);
});
test('a lost answer is asked for once more, a refusal is not', async () => {
  let asked = 0;
  const flaky = await standIn((req, res) => {
    if (++asked === 1) return req.socket.destroy();
    send(res, 200, { d: { results: [] } });
  });
  assert.deepEqual((await flaky.sap.codes()).plants, []);
  assert.equal(asked, 4);                              // the lost one, then three lists
  asked = 0;
  const busy = await standIn((_, res) => { asked++; send(res, 503, 'Service Unavailable'); });
  await fails(busy.sap.codes(), 'unreachable', /HTTP 503/);
  assert.equal(asked, 2);
  asked = 0;
  const broken = await standIn((_, res) => { asked++; send(res, 500, refusal('SY/530', 'Internal error')); });
  await fails(broken.sap.codes(), 'service', /Internal error/);
  assert.equal(asked, 1);
  await fails(sapOn(() => ({ url: 'http://127.0.0.1:1' })).codes(), 'unreachable', /ECONNREFUSED/);
});
test('a list that ends in the middle is an error, not a short list', async () => {
  const page = (n: number, next?: string) => ({ d: { results: Array(n).fill({ plant: '1000', company_code: '1000', name: 'x' }), __next: next } });
  const second = async (answer: (res: http.ServerResponse) => void) =>
    (await standIn((req, res) => req.url!.includes('skiptoken') ? answer(res)
      : send(res, 200, page(4, 'http://sap-inside:8000/x?$skiptoken=4')))).sap;
  assert.equal((await (await second(res => send(res, 200, page(2)))).codes()).plants.length, 6, 'the name in the link does not matter');
  await fails((await second(res => send(res, 500, 'dump'))).codes(), 'service');
  const cutOff = await second(res => { res.writeHead(200).write('{"d":{"results":['); setTimeout(() => res.destroy(), 20); });
  await fails(cutOff.codes(), 'unreachable');
  await fails((await second(res => send(res, 200, '<html>Log on</html>'))).codes(), 'service', /without data/);
  await fails((await second(res => send(res, 200, { d: {} }))).codes(), 'service', /without a list/);
});
test('an asset without its amounts is refused, whole amounts get their two places', async () => {
  const good = {
    company_code: '1000', asset_no: '200012', sub_no: '0', asset_class: '2000', description: 'x', holder_no: '61',
    cost_center: '', plant: '1000', location: '', room: '', tag_no: '', serial_no: '', quantity: '1', completeness: '2',
    first_acq_date: null, deactivation_date: null, dep_key: '', life_years: '5', life_periods: '0', dep_start: null,
    plan_date: null, plan_apc: '-5', plan_nbv: '0.5', orig_asset: '',
  };
  const answer = async (d: object) =>
    (await standIn((_, res) => send(res, 200, { d }))).sap.asset(key('200012-0'), '2027-02-03');
  const a = await answer(good);
  assert.deepEqual([a.apc, a.nbv, a.quantity, a.holder_no], ['-5.00', '0.50', '1.000', '00000061']);
  await fails(answer({ ...good, plan_apc: undefined }), 'service', /plan_apc is not an amount/);
  await fails(answer({}), 'service', /without an asset number/);

  // a service of an older version: empty is an answer, a field that is not there would look like one
  const nobody = await answer({ ...good, holder_no: '00000000' });
  assert.deepEqual([nobody.holder_no, nobody.location, nobody.deactivation_date], [null, null, null]);
  for (const field of Object.keys(good))
    await fails(answer({ ...good, [field]: undefined }), 'service', /asset number|not an amount|is missing/);
  await fails(answer({ ...good, holder_no: undefined }), 'service', /^holder_no is missing in the answer$/);
});
test('SAP that stalls is given up', { timeout: 20_000 }, async () => {
  const { sap } = await standIn((_, res) => { res.writeHead(200).write('{"d":'); });       // and then nothing more
  const t0 = Date.now();
  await fails(sap.asset(key('200012-0'), '2027-02-03'), 'unreachable');
  assert.ok(Date.now() - t0 < 12_000, 'before the browser gives up after 15 seconds');
});

const move: Change = {
  message_id: '15', kind: 'MOVE', company_code: '1000', asset_no: '000000200012', sub_no: '0000', effective_on: '2027-02-15',
  fields: 'location,room', location: 'WELD', room: 'W-02', holder_no: null,
};
/** SAP Gateway as a writer sees it: a token that belongs to a cookie, and that can become too old. */
async function writer(answer: (res: http.ServerResponse, body: string) => void) {
  const log: string[] = [];
  let session = 0;
  const s = await standIn((req, res, body) => {
    log.push(`${req.method} ${req.headers['x-csrf-token'] ?? ''} ${req.headers.cookie ?? ''}`.trim());
    if (req.headers['x-csrf-token'] === 'Fetch')
      return send(res, 200, { d: {} }, { 'x-csrf-token': `t${++session}`, 'set-cookie': `SID=s${session}; path=/; HttpOnly` });
    if (req.method === 'GET') return answer(res, '');
    if (req.headers['x-csrf-token'] !== `t${session}` || req.headers.cookie !== `SID=s${session}`)
      return send(res, 403, 'CSRF token validation failed', { 'x-csrf-token': 'Required' });
    answer(res, body);
  });
  return { ...s, log, expire: () => { session += 100; } };
}
test('writing: one token for many changes, a new one when it is too old', async () => {
  const bodies: any[] = [];
  const w = await writer((res, body) => {
    bodies.push(JSON.parse(body));
    send(res, 201, { d: { ...bodies.at(-1), done: 'X', written: '', changed_at: '2027-02-15T15:30:05' } });
  });
  assert.deepEqual(await w.sap.change(move), { done: true, written: false, changedAt: '2027-02-15T15:30:05' });
  await w.sap.change(move);
  assert.deepEqual(w.log, ['GET Fetch', 'POST t1 SID=s1', 'POST t1 SID=s1']);
  w.expire();
  await w.sap.change(move);
  assert.deepEqual(w.log.slice(3), ['POST t1 SID=s1', 'GET Fetch SID=s1', 'POST t102 SID=s102']);
  const { holder_no, ...sent } = move;                 // null is not sent: SAP Gateway takes no null for a text
  assert.deepEqual(bodies[0], { ...sent, effective_on: `/Date(${Date.UTC(2027, 1, 15)})/` });
});
test('writing: the token is asked for once, so a SAP that hangs costs a message one time limit and not two', async () => {
  let asked = 0;
  const silent = await standIn((_, res) => { asked++; res.destroy(); });
  await fails(silent.sap.change(move), 'unreachable');
  assert.equal(asked, 1);
});
test('writing: a refusal carries class and number of the message, and nothing is sent twice', async () => {
  const locked = await writer(res => send(res, 400, refusal('AA/003', 'Asset 200012-0 is being processed')));
  await assert.rejects(locked.sap.change(move),
    (e: SapError) => { assert.deepEqual([e.kind, e.id, e.no], ['refused', 'AA', '003']); return true; });
  const lost = await writer(res => res.destroy());
  await fails(lost.sap.change(move), 'unreachable');
  for (const w of [locked, lost]) assert.equal(w.log.filter(l => l.startsWith('POST')).length, 1);
});
test('a change in the simulated SAP: locked, then the answer is lost, then SAP tells what it has done', async () => {
  assert.equal(await sap.changeResult('15'), null);
  await sim('lock', { asset: '200012-0', user: 'AAUSER01' });
  await fails(sap.change(move), 'refused', /AAUSER01/);
  await sim('unlock', { asset: '200012-0' });
  await sim('lose-answer', {});
  await fails(sap.change(move), 'unreachable');
  const { done, written } = (await sap.changeResult('15'))!;
  assert.deepEqual([done, written], [true, true]);
  assert.equal((await sap.asset(key('200012-0'), '2027-02-15')).room, 'W-02');
  assert.equal((await sap.asset(key('200012-0'), '2027-02-14')).room, 'W-01');
});
test('what became of a message: the answer, or null when SAP never got it', async () => {
  const known = await writer(res => send(res, 200, { d: { message_id: '15', done: 'X', written: 'X', changed_at: '' } }));
  assert.deepEqual(await known.sap.changeResult('15'), { done: true, written: true, changedAt: null });
  const unknown = await writer(res => send(res, 404, refusal('ZAMS/006', 'Message 15 is not known')));
  assert.equal(await unknown.sap.changeResult('15'), null);
  const missing = await writer(res => send(res, 403, refusal('/IWFND/MED/170', 'No service found')));
  await fails(missing.sap.changeResult('15'), 'service');
});

test('a certificate in place of the password', async () => {
  const dir = mkdtempSync(join(tmpdir(), 'ams-tls-')), file = (name: string) => join(dir, name);
  const openssl = (...args: string[]) => execFileSync('openssl', args, { cwd: dir, stdio: 'pipe' });
  openssl('req', '-x509', '-newkey', 'rsa:2048', '-nodes', '-keyout', 'ca.key', '-out', 'ca.crt', '-days', '2', '-subj', '/CN=Test CA');
  for (const name of ['localhost', 'AMSRFC01']) {
    openssl('req', '-newkey', 'rsa:2048', '-nodes', '-keyout', `${name}.key`, '-out', `${name}.csr`, '-subj', `/CN=${name}`);
    openssl('x509', '-req', '-in', `${name}.csr`, '-CA', 'ca.crt', '-CAkey', 'ca.key', '-CAcreateserial', '-out', `${name}.crt`);
  }
  const tls = await startSap({ SAP_CA: file('ca.crt'), SAP_TLS_KEY: file('localhost.key'), SAP_TLS_CERT: file('localhost.crt') });
  // Node reads the certificate of a private CA only when it starts, so this one runs in a program of its own
  const ask = (env: Record<string, string>) => execFileSync('node', ['--input-type=module', '-e',
    `import { sap } from '${ROOT}/server/sap/index.ts'; console.log(String(await sap.codes().then(c => c.plants.length, e => e.kind)))`],
    { env: { ...process.env, SAP_URL: `https://localhost:${tls}`, NODE_EXTRA_CA_CERTS: file('ca.crt'), SAP_PASSWORD: 'wrong', ...env } }).toString().trim();
  assert.equal(ask({ SAP_CERT: file('AMSRFC01.crt'), SAP_KEY: file('AMSRFC01.key') }), '2');
  assert.equal(ask({}), 'login', 'without a certificate the wrong password counts');
});
