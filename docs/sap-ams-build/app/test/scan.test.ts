import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import http from 'node:http';
import { after, before, test } from 'node:test';
import { tagFromScan } from '../shared/tag.ts';

test('tag number from the QR link and from the keyboard', () => {
  assert.equal(tagFromScan('https://tag.example.com/TC-MC-0012'), 'TC-MC-0012');
  assert.equal(tagFromScan('https://old-name.example.org/TC-MC-0012?x=1'), 'TC-MC-0012');   // the domain may change
  assert.equal(tagFromScan(' tc-mc-0012 '), 'TC-MC-0012');
  assert.equal(tagFromScan('https://evil.example.net/login'), null);
  assert.equal(tagFromScan('200012'), null);                                                // an SAP number is not a tag
  assert.equal(tagFromScan(''), null);
});

let sap: ReturnType<typeof spawn>, sapZeros: ReturnType<typeof spawn>, readAsset: typeof import('../server/sap.ts').readAsset, today: typeof import('../server/sap.ts').today;
const key = { companyCode: '1000', assetNo: '000000200012', subNo: '0000' };

before(async () => {
  process.env.SAP_URL = 'http://localhost:8090';
  const start = (env: object) => spawn('node', ['mock-sap/server.mjs'], { env: { ...process.env, ...env } });
  sap = start({ SAP_PORT: '8090' });
  sapZeros = start({ SAP_PORT: '8092', SAP_ZEROS: '1' });
  await Promise.all([sap, sapZeros].map(p => new Promise(r => p.stdout!.on('data', d => String(d).includes('simulated SAP') && r(null)))));
  ({ readAsset, today } = await import('../server/sap.ts'));
});
after(() => { sap.kill(); sapZeros.kill(); });

test('today is the day in Thailand, also between midnight and 07:00', () => {
  assert.equal(today(new Date('2027-02-15T17:30:00Z')), '2027-02-16');
  assert.equal(today(new Date('2027-02-15T16:59:00Z')), '2027-02-15');
});

test('the room follows the date that was asked', async () => {
  assert.equal((await readAsset(key, '2027-02-14')).room, 'W-01');
  assert.equal((await readAsset(key, '2027-02-15')).room, 'W-02');
  assert.equal((await readAsset(key, '2027-02-16')).room, 'W-02');
});

test('the asset number is complete, with or without the zeros in the answer', async () => {
  for (const port of ['8090', '8092']) {
    process.env.SAP_URL = `http://localhost:${port}`;
    const a = await readAsset(key, '2027-02-16');
    assert.deepEqual([a.assetNo, a.subNo, a.costCenter], ['000000200012', '0000', '0000001010']);
  }
  process.env.SAP_URL = 'http://localhost:8090';
});

test('an unknown asset is not the same as an SAP that does not answer', async () => {
  await assert.rejects(readAsset({ ...key, assetNo: '000000999999' }, '2027-02-16'), { kind: 'not_found' });
});

/** A stand-in for SAP that always gives the same answer and counts the calls. */
async function always(status: number, type: string, body: string) {
  const s = http.createServer((_, res) => { s.calls++; res.writeHead(status, { 'content-type': type }); res.end(body); }) as http.Server & { calls: number };
  s.calls = 0;
  await new Promise<void>(r => s.listen(0, '127.0.0.1', r));
  process.env.SAP_URL = `http://127.0.0.1:${(s.address() as { port: number }).port}`;
  return s;
}
const gatewayError = (code: string, value: string) => JSON.stringify({ error: { code, message: { lang: 'en', value } } });

test('a service that is not active is not reported as a missing asset or a missing permission', async () => {
  for (const status of [403, 404]) {
    const off = await always(status, 'application/json', gatewayError('/IWFND/MED/170', "No service found for namespace '', name 'ZAMS_ASSET_V1_SRV', version '0001'"));
    await assert.rejects(readAsset(key, '2027-02-16'), { kind: 'service' });
    off.close();
  }
});

test('200 without an OData answer, for example a logon page, is an error', async () => {
  for (const body of ['<html>logon</html>', '{"x":1}']) {
    const odd = await always(200, 'text/html', body);
    await assert.rejects(readAsset(key, '2027-02-16'), { kind: 'service' });
    odd.close();
  }
});

test('a date before the first interval is an error, not an empty room', async () => {
  process.env.SAP_URL = 'http://localhost:8090';
  await assert.rejects(readAsset(key, '1899-12-31'), { kind: 'no_location' });
});

// keep this one last: after a refused login AMS does not call SAP again until it is restarted
test('a refused login stops further calls, so that SAP does not lock the user', async () => {
  const shut = await always(401, 'text/html', '');
  await assert.rejects(readAsset(key, '2027-02-16'), { kind: 'login' });
  await assert.rejects(readAsset(key, '2027-02-16'), { kind: 'login' });
  assert.equal(shut.calls, 1);
  shut.close();
});
