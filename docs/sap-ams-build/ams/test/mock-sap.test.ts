// The simulated SAP over HTTP: the three services that read, the calendar of the company, rights, login and bad requests.
import assert from 'node:assert/strict';
import { execFileSync, spawn, spawnSync, type ChildProcess } from 'node:child_process';
import { mkdtempSync, readFileSync } from 'node:fs';
import https from 'node:https';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { after, before, test } from 'node:test';

const ROOT = join(import.meta.dirname, '..'), PATH = '/sap/opu/odata/sap';
const LOGIN = 'Basic ' + Buffer.from('AMSRFC01:demo').toString('base64');
const started: ChildProcess[] = [];

/** Starts a simulated SAP on a free port and gives back its port. */
const start = (env: Record<string, string> = {}) => new Promise<number>((ok, no) => {
  const p = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0', ...env } });
  started.push(p);
  p.stdout.on('data', d => { const port = /simulated SAP on (\d+)/.exec(String(d))?.[1]; if (port) ok(+port); });
  p.stderr.on('data', d => process.stderr.write(d));
  p.on('exit', c => no(new Error(`the simulated SAP ended with ${c}`)));
});
after(() => { for (const p of started) { p.removeAllListeners('exit'); p.kill(); } });

const ASSETS = 'ZAMS_ASSET_V1_SRV/AssetSet';
const assetsOf = (day: string) => `${ASSETS}?$filter=company_code eq '1000' and key_date eq datetime'${day}T00:00:00'`;
const valuesOf = (year: string, period: string) => 'ZAMS_VALUE_V1_SRV/PostedValueSet?$filter=company_code eq \'1000\''
  + ` and area eq '01' and fiscal_year eq '${year}' and period eq '${period}'`;

type Row = Record<string, any>;
interface Answer { status: number; headers: Headers; d: any; error: { code: string; message: { value: string } } }
/** One SAP with the calls the tests need. */
function client(port: number) {
  const base = `http://127.0.0.1:${port}`;
  const get = async (path: string, headers: Record<string, string> = {}): Promise<Answer> => {
    const url = path.startsWith('http') ? path : `${base}${PATH}/${path}${path.includes('?') ? '&' : '?'}$format=json`;
    const r = await fetch(url, { headers: { authorization: LOGIN, ...headers } });
    return { status: r.status, headers: r.headers, ...(await r.json().catch(() => ({}))) };
  };
  const all = async (path: string) => {                   // follows __next like every reader has to
    const rows: Row[] = []; let pages = 0;
    for (let next: string | undefined = path; next; pages++) {
      const a: Answer = await get(next);
      assert.equal(a.status, 200, a.error?.message.value);
      rows.push(...a.d.results); next = a.d.__next;
    }
    return Object.assign(rows, { pages });
  };
  const sim = async (what: string, body: object = {}) => {
    const r = await fetch(`${base}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) });
    return { status: r.status, ...(await r.json()) as any };
  };
  const list = (day: string) => all(assetsOf(day));
  const one = (no: string, day: string) => {
    const [asset, sub] = no.split('-');
    return get(`ZAMS_ASSET_V1_SRV/AssetSet(company_code='1000',asset_no='${asset.padStart(12, '0')}',`
      + `sub_no='${sub.padStart(4, '0')}',key_date=datetime'${day}T00%3A00%3A00')`);
  };
  const values = (year: string, period: string) => all(valuesOf(year, period));
  return { base, get, all, sim, list, one, values };
}
const sum = (rows: Row[], field: string) => rows.reduce((s, r) => s + Number(r[field]), 0);
const find = (rows: Row[], no: string) => rows.find(r => `${r.asset_no}-${r.sub_no}` === no)!;
const day = (text: string) => `/Date(${Date.parse(text)})/`;

let live: ReturnType<typeof client>, yearEnd: ReturnType<typeof client>;
before(async () => {
  const [a, b] = await Promise.all([start({ SAP_PAGE: '5' }), start({ SAP_DAY: '2028-01-02' })]);
  live = client(a); yearEnd = client(b);
});

test('the year on the calendar: assets, places and values appear on their day', async t => {
  await t.test('12.01.2027: the first reading, in pages of five', async () => {
    const rows = await live.list('2027-01-12');
    assert.equal(rows.length, 14); assert.equal(rows.pages, 3);
    assert.equal(new Set(rows.map(r => r.asset_no + r.sub_no)).size, 14);
    assert.deepEqual(find(rows, '200012-0'), (await live.one('200012-0', '2027-01-12')).d);
    const ordered = find(rows, '200013-0');              // the compressor has a record, but the goods are not here yet
    assert.deepEqual([ordered.tag_no, ordered.first_acq_date, ordered.plan_apc], ['TC-MC-0014', null, '0.00']);
  });
  await t.test('31.12.2026: 11 assets, costs 44,802,000, book value 23,017,000', async () => {
    const rows = await live.values('2026', '012');
    assert.deepEqual([rows.length, sum(rows, 'apc'), sum(rows, 'nbv')], [11, 44802000, 23017000]);
  });
  await t.test('20.01.2027: the UPS moves to a record in the right class', async () => {
    await live.sim('day', { date: '2027-01-21' });
    const rows = await live.list('2027-01-21'), old = find(rows, '200015-0'), ups = find(rows, '320017-0');
    assert.deepEqual([old.deactivation_date, old.plan_apc], [day('2027-01-20'), '0.00']);
    assert.deepEqual([ups.orig_asset, ups.cost_center, ups.plan_nbv], ['000000200015-0000', '', '72000.00']);
    assert.equal(find(rows, '200013-0').first_acq_date, day('2027-01-20'));
  });
  await t.test('the run of January is posted on 2 February', async () => {
    await live.sim('day', { date: '2027-02-01' });
    assert.equal(find(await live.list('2027-02-01'), '320017-0').cost_center, '1040');
    assert.equal(sum(await live.values('2027', '001'), 'period_dep'), 0);
    await live.sim('day', { date: '2027-02-03' });
    const rows = await live.values('2027', '001');
    assert.deepEqual([rows.length, sum(rows, 'apc'), sum(rows, 'nbv')], [14, 46890000, 24771500]);
    assert.equal(sum(rows, 'period_dep'), 333500);
  });
  await t.test('what AMS or the accountant wrote stays when the days go on', async () => {
    await live.sim('change', { asset: '200012-0', from: '2027-02-15', fields: { room: 'W-02' } });
    await live.sim('day', { date: '2027-04-01' });
    assert.equal((await live.one('200012-0', '2027-02-14')).d.room, 'W-01');
    assert.equal((await live.one('200012-0', '2027-04-01')).d.room, 'W-02');
    const { anlz } = await live.sim('state', { asset: '200012-0' });
    assert.deepEqual(anlz.map((r: Row) => [r.adatu, r.bdatu, r.raumn]),
      [['19000101', '20270214', 'W-01'], ['20270215', '99991231', 'W-02']]);
  });
  await t.test('01.04.2027: the forklift belongs to the warehouse, the day before it did not', async () => {
    const place = async (d: string) => {
      const a = (await live.one('310005-0', d)).d;
      return [a.cost_center, a.plant, a.location];
    };
    assert.deepEqual(await place('2027-03-31'), ['1010', '1000', 'PRESS']);
    assert.deepEqual(await place('2027-04-01'), ['1030', '1100', 'WH01']);
  });
  await t.test('15.06.2027: the coating line becomes two machines', async () => {
    assert.equal((await live.one('400005-0', '2027-04-01')).d.plan_apc, '1000000.00');
    assert.equal((await live.one('200020-0', '2027-04-01')).status, 404);
    await live.sim('day', { date: '2027-06-15' });
    const rows = await live.list('2027-06-15');
    assert.deepEqual(['400005-0', '200020-0', '200021-0'].map(no => find(rows, no).plan_apc), ['0.00', '900000.00', '600000.00']);
  });
  await t.test('30.11.2027: 45 of 50 chairs are left', async () => {
    await live.sim('day', { date: '2027-11-30' });
    const chairs = (await live.one('500003-0', '2027-11-30')).d;
    assert.deepEqual([chairs.quantity, chairs.plan_apc, chairs.plan_nbv], ['45.000', '81000.00', '27000.00']);
    assert.equal(chairs.deactivation_date, null);
  });
  await t.test('the calendar does not go back', async () => {
    const a = await live.sim('day', { date: '2027-01-11' });
    assert.equal(a.status, 400); assert.match(a.error.message.value, /only moves forward/);
  });
});

test('posted values of June: the welding machine, and the machine that was sold on the 30th', async () => {
  const rows = await yearEnd.values('2027', '006');
  assert.equal(find(rows, '200012-0').nbv, '1060000.00');
  assert.deepEqual(find(rows, '200005-0').apc, '0.00');
  assert.equal(find(rows, '200005-0').period_dep, '10000.00');
  assert.equal(sum(rows, 'period_dep'), 368000);
  assert.equal(find(rows, '200012-0').value_date, day('2027-06-30'));
});

test('the end of the year equals the handbook, posted and planned', async () => {
  const posted = await yearEnd.values('2027', '012'), planned = await yearEnd.list('2027-12-31');
  assert.deepEqual([posted.length, sum(posted, 'apc'), sum(posted, 'nbv')], [15, 48075000, 22607500]);
  assert.deepEqual([planned.length, sum(planned, 'plan_apc'), sum(planned, 'plan_nbv')], [20, 48075000, 22607500]);
  for (const p of posted) assert.equal(find(planned, `${p.asset_no}-${p.sub_no}`).plan_nbv, p.nbv);
});

test('a year without plan values is an error, a plan of zero is not', async () => {
  assert.equal((await yearEnd.list('2028-01-02')).length, 20, 'assets that left in 2027 need no plan for 2028');
  const early = await yearEnd.get(assetsOf('2029-01-02'));               // nobody has carried the balance forward to 2029
  assert.deepEqual([early.status, early.error.message.value],
    [404, 'No plan values for this fiscal year: 000000110001-0000']);
  assert.equal((await yearEnd.one('200007-0', '2025-06-30')).d.room, 'P-01', 'where it stood in a past year needs no plan');
});

test('a column of ANLC without a value does not swallow the depreciation', async () => {
  const { anlc } = await yearEnd.sim('state', { asset: '200012-0' });
  const { ok } = await yearEnd.sim('put', { table: 'ANLC', row: { ...anlc.find((r: Row) => r.gjahr === '2027'), zusaa: null } });
  assert.ok(ok);
  assert.equal((await yearEnd.one('200012-0', '2027-12-31')).d.plan_nbv, '940000.00');
});

test('codes, with the name in the language that was asked for', async () => {
  const [plants, places, centers, thai] = await Promise.all(
    ['PlantSet', 'LocationSet', 'CostCenterSet', 'CostCenterSet?sap-language=TH']
      .map(set => yearEnd.all(`ZAMS_CODE_V1_SRV/${set}`)));
  assert.deepEqual(plants.map(p => [p.plant, p.company_code, p.name]),
    [['1000', '1000', 'Rayong Plant'], ['1100', '1000', 'Bangna DC']]);
  assert.deepEqual(places.map(p => p.location), ['OFFICE', 'PAINT', 'PRESS', 'WELD', 'WH01']);
  assert.deepEqual(centers.map(c => [c.cost_center, c.name]),
    [['1010', 'Production'], ['1020', 'Maintenance'], ['1030', 'Warehouse Bangna'], ['1040', 'Office']]);
  assert.equal(thai[0].name, 'ฝ่ายผลิต');
  await yearEnd.sim('put', { table: 'T499S', row: { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' } });
  assert.equal((await yearEnd.all('ZAMS_CODE_V1_SRV/LocationSet')).length, 6);
});

test('a missing right refuses the whole list, never a shorter one', async () => {
  await yearEnd.sim('right', { object: 'A_S_ANLKL', asset_class: '00003200', on: false });
  const list = await yearEnd.get(assetsOf('2027-12-31'));
  assert.deepEqual([list.status, list.error.message.value], [403, 'No authorization for this asset: asset class 00003200']);
  assert.equal((await yearEnd.get(valuesOf('2027', '012'))).status, 403);
  assert.equal((await yearEnd.one('320015-0', '2027-12-31')).error.message.value, 'No authorization for this asset');
  assert.equal((await yearEnd.one('200012-0', '2027-12-31')).status, 200);
  await yearEnd.sim('right', { object: 'A_S_ANLKL', on: true });
  assert.equal((await yearEnd.list('2027-12-31')).length, 20);

  await yearEnd.sim('right', { object: 'S_SERVICE', on: false });
  assert.equal((await yearEnd.get('ZAMS_CODE_V1_SRV/PlantSet')).error.code, '/IWFND/CM_CONSUMER/101');
  await yearEnd.sim('right', { object: 'S_SERVICE', on: true });

  // the usual case: one entry of the role is missing, the other services answer
  const values = 'ZAMS_VALUE_V1_SRV', codes = 'ZAMS_CODE_V1_SRV/PlantSet';
  await yearEnd.sim('right', { object: 'S_SERVICE', service: values, on: false });
  const refused = await yearEnd.get(valuesOf('2027', '012'));
  assert.deepEqual([refused.status, refused.error.message.value], [403, `No authorization to access Service '${values}'`]);
  assert.equal((await yearEnd.get(codes)).status, 200);
  await yearEnd.sim('right', { object: 'S_SERVICE', service: values, on: true });
  assert.equal((await yearEnd.get(valuesOf('2027', '012'))).status, 200);
  await yearEnd.sim('right', { object: 'S_SERVICE', service: values, on: false });
  await yearEnd.sim('right', { object: 'S_SERVICE', on: true });
  assert.equal((await yearEnd.get(valuesOf('2027', '012'))).status, 200, 'without a name everything comes back');
  assert.equal((await yearEnd.sim('right', { object: 'S_SERVICE', service: 'ZAMS_VALUES', on: false })).status, 400, 'misspelt');
});

test('a bad question gets a clear answer', async () => {
  const ask = async (path: string) => { const a = await yearEnd.get(path); return [a.status, a.error.message.value]; };
  assert.deepEqual((await yearEnd.one('999999-0', '2027-12-31')).error.message.value, 'Asset not found');
  assert.deepEqual((await yearEnd.one('200012-0', '1899-12-31')).error.message.value, 'No location for this date');
  assert.deepEqual(await ask(`${ASSETS}?$filter=company_code eq '1000'`),
    [400, "Filter not supported: key_date eq '...' is missing or too long"]);
  assert.deepEqual(await ask(`${ASSETS}?$filter=company_code eq '1000' or company_code eq '2000'`),
    [400, "Filter not supported: company_code eq '...' is missing or too long"]);
  assert.deepEqual(await ask(`${assetsOf('2027-12-31')} and plant eq '1100'`), [400, 'Filter not supported: plant']);
  assert.deepEqual(await ask(assetsOf('2027-12-31').replace("'1000'", "'2000'")), [404, 'No assets in this company code: 2000']);
  assert.deepEqual(await ask(assetsOf('2027-12-31').replace("'1000'", "'10001'")),
    [400, "Filter not supported: company_code eq '...' is missing or too long"], 'not the assets of company 1000');
  assert.deepEqual(await ask("ZAMS_CODE_V1_SRV/PlantSet?$filter=plant eq '9999'"), [400, 'Filter not supported: plant']);
  assert.deepEqual(await ask("ZAMS_CODE_V1_SRV/PlantSet?$filter=plant eq '1000' or name eq 'x'"),
    [400, 'Filter not supported: only name eq value, joined by and'], 'not all plants');
  for (const option of ['$top=1', '$skip=1', '$orderby=description desc', '$inlinecount=allpages'])
    assert.deepEqual(await ask(`${assetsOf('2027-12-31')}&${option}`),
      [400, 'Filter not supported: $top, $skip, $orderby, $count, $inlinecount']);
  assert.equal((await yearEnd.get(`${ASSETS}?$filter=color eq 'red'`)).status, 400);
  assert.equal((await yearEnd.get(valuesOf('2027', 'June'))).status, 400);
  assert.equal((await yearEnd.get(valuesOf('2027', '017'))).status, 400, 'a year ends with period 016');
  assert.equal((await yearEnd.get('ZAMS_NOTHING_SRV/AssetSet')).status, 403);
  assert.equal((await yearEnd.get('ZAMS_ASSET_V1_SRV/NothingSet')).status, 404);
  assert.equal((await yearEnd.sim('nothing')).status, 404);
  assert.equal((await yearEnd.sim('change', { asset: '999999-0', fields: { room: 'X' } })).status, 400);
});

test('without the transpiled ABAP it says which command is missing', () => {
  const env = { ...process.env, SAP_PORT: '0', ABAP_OUTPUT: 'abap/nothing-here' };
  const { status, stderr } = spawnSync('node', ['mock-sap/server.mjs'], { cwd: ROOT, env, encoding: 'utf8' });
  assert.equal(status, 1);
  assert.match(stderr, /^Run npm run abap:build first[^\n]*\n$/, 'one line, no stack trace');
});

test('many readers at the same time all get their own answer', async () => {
  const assets = ['200007-0', '200008-0', '200009-0', '200012-0', '310005-0', '999999-0'];
  const answers = await Promise.all(Array.from({ length: 30 }, (_, i) => yearEnd.one(assets[i % 6], '2027-12-31')));
  answers.forEach((a, i) => assert.equal(a.status === 200 ? `${a.d.asset_no}-0` : '999999-0', assets[i % 6]));
});

test('login, session token and an SAP that is down', async () => {
  assert.equal((await fetch(`${yearEnd.base}${PATH}/ZAMS_CODE_V1_SRV/`)).status, 401);
  const post = (headers: Record<string, string>) => fetch(`${yearEnd.base}${PATH}/ZAMS_ASSET_V1_SRV/AssetSet`,
    { method: 'POST', body: '{}', headers: { authorization: LOGIN, accept: 'application/json', ...headers } });
  const without = await post({});
  assert.deepEqual([without.status, without.headers.get('x-csrf-token')], [403, 'Required']);
  const service = await yearEnd.get('ZAMS_ASSET_V1_SRV/', { 'x-csrf-token': 'Fetch' });
  assert.deepEqual(service.d, { EntitySets: ['AssetSet'] });
  const token = service.headers.get('x-csrf-token')!, cookie = service.headers.get('set-cookie')!.split(';')[0];
  assert.equal((await post({ 'x-csrf-token': token })).status, 403, 'a token without its session is worth nothing');
  assert.equal((await post({ 'x-csrf-token': token, cookie })).status, 501, 'let in, but this service only reads');

  await yearEnd.sim('down', { on: true });
  await assert.rejects(yearEnd.get('ZAMS_CODE_V1_SRV/PlantSet'), /fetch failed/);
  await yearEnd.sim('down', { on: false });
  assert.equal((await yearEnd.get('ZAMS_CODE_V1_SRV/PlantSet')).status, 200);
});

test('without $format=json SAP answers in XML, and $metadata names keys and types', async () => {
  const plain = (path: string) => fetch(`${yearEnd.base}${PATH}/${path}`, { headers: { authorization: LOGIN } });
  const xml = await plain('ZAMS_CODE_V1_SRV/PlantSet');
  assert.match(xml.headers.get('content-type')!, /atom\+xml/);
  const text = await (await plain('ZAMS_ASSET_V1_SRV/$metadata')).text();
  assert.match(text, /<Property Name="key_date" Type="Edm.DateTime" Precision="7" Nullable="false"\/>/);
  assert.match(text, /<Property Name="plan_nbv" Type="Edm.Decimal" Precision="13" Scale="2"/);
  assert.match(text, /<EntitySet Name="AssetSet" EntityType="ZAMS_ASSET_V1_SRV.Asset"\/>/);
});

test('HTTPS: the certificate of the technical user replaces the password', async () => {
  const dir = mkdtempSync(join(tmpdir(), 'sap-tls-')), file = (name: string) => join(dir, name);
  const openssl = (...args: string[]) => execFileSync('openssl', args, { cwd: dir, stdio: 'pipe' });
  const newKey = ['-newkey', 'rsa:2048', '-nodes'];
  openssl('req', '-x509', ...newKey, '-keyout', 'ca.key', '-out', 'ca.crt', '-days', '2', '-subj', '/CN=Test CA');
  for (const name of ['localhost', 'AMSRFC01', 'SOMEBODY']) {
    openssl('req', ...newKey, '-keyout', `${name}.key`, '-out', `${name}.csr`, '-subj', `/CN=${name}`);
    openssl('x509', '-req', '-in', `${name}.csr`, '-CA', 'ca.crt', '-CAkey', 'ca.key', '-CAcreateserial', '-out', `${name}.crt`);
  }
  const port = await start({ SAP_CA: file('ca.crt'), SAP_TLS_KEY: file('localhost.key'), SAP_TLS_CERT: file('localhost.crt') });
  const status = (user?: string) => new Promise<number>((ok, no) => {
    const own = user && { key: readFileSync(file(`${user}.key`)), cert: readFileSync(file(`${user}.crt`)) };
    const path = `${PATH}/ZAMS_CODE_V1_SRV/PlantSet?$format=json`, ca = readFileSync(file('ca.crt'));
    https.get({ host: 'localhost', family: 4, port, path, ca, agent: false, ...own }, r => { r.resume(); ok(r.statusCode!); })
      .on('error', no);
  });
  assert.deepEqual([await status('AMSRFC01'), await status('SOMEBODY'), await status()], [200, 401, 401]);
});
