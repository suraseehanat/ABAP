// A period from the word of the accountant to the screens: confirm, read, compare, publish.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { setNow } from '../server/clock.ts';
import { readAll } from '../server/jobs/sync.ts';
import { confirmPeriod, readPosted } from '../server/jobs/values.ts';
import { routes as itemRoutes } from '../server/routes/items.ts';
import { routes } from '../server/routes/values.ts';
import { MESSAGES } from '../shared/messages.ts';
import type { PeriodPage, PeriodView } from '../shared/types.ts';
import { proxyTo } from './proxy.ts';
import { world } from './world.ts';

const ROOT = join(import.meta.dirname, '..');
let sapProcess: ChildProcess, w: Awaited<ReturnType<typeof world>>, accounting: Awaited<ReturnType<typeof w.as>>;
const sim = (what: string, body: object = {}) => fetch(`${process.env.SAP_URL}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) });
async function goTo(date: string, time: string) {
  await sim('day', { date }); setNow(`${date}T${time}:00+07:00`);
  accounting = await w.as('acc.asset');                // a session lasts ten hours
}
before(async () => {
  sapProcess = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0' } });
  const port = await new Promise((ok, no) => {
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1]));
    sapProcess.on('exit', () => no(new Error('the simulated SAP did not start')));
  });
  process.env.SAP_URL = `http://127.0.0.1:${port}`;
  w = await world([...routes, ...itemRoutes], '2027-01-12T05:00:00+07:00');
});
after(async () => { sapProcess.kill(); await w.stop(); });

const amounts = (...a: string[]) => Object.fromEntries(['00001100', '00002000', '00003100', '00003200', '00005000'].map((c, i) => [c, a[i]]));
const DECEMBER = { company: '1000', year: 2026, period: 12, amounts: amounts('150000', '129000', '15000', '1000', '2500') };
const JANUARY = { company: '1000', year: 2027, period: 1, amounts: amounts('150000', '137000', '40000', '4000', '2500') };
const page = async (): Promise<PeriodPage> => (await accounting.get('/periods')).body;
/** Confirms and waits for the reading that starts by itself. */
async function confirm(body: object): Promise<PeriodView> {
  const answer = await accounting.post('/periods', body);
  assert.equal(answer.status, 200, JSON.stringify(answer.body));
  for (;;) {
    const view = (await page()).periods.find(p => p.run?.runId === answer.body.runId);
    if (view?.run?.finishedAt) return view;
    await new Promise(ok => setTimeout(ok, 20));
  }
}
const publish = (p: { company: string; year: number; period: number }) => accounting.post('/periods/publish', p);
const posted = async (itemId: string) => (await accounting.get(`/items/${itemId}/values`)).body.values.find((v: any) => v.valueType === 'posted');

test('before the register was read there are no classes to confirm', async () => {
  accounting = await w.as('acc.asset');
  const p = await page();
  assert.deepEqual([p.periods, p.classes], [[], []]);
  assert.deepEqual(p.next, { company: '1000', year: 2026, period: 12, from: '2026-12-31', open: true });
  await readAll(w.db);
  assert.deepEqual((await page()).classes, ['00001100', '00002000', '00003100', '00003200', '00005000']);
});
test('December 2026: 11 assets, and nobody sees the values before they are published', async () => {
  const view = await confirm(DECEMBER);
  assert.deepEqual([view.status, view.valueDate, view.run!.readCount, view.run!.about], ['รอเผยแพร่', '2026-12-31', 11, '12/2026']);
  assert.deepEqual(view.lines.map(l => [l.assetClass, l.assets, l.read, l.difference]), [
    ['00001100', 1, '150000.00', '0.00'], ['00002000', 6, '129000.00', '0.00'], ['00003100', 1, '15000.00', '0.00'],
    ['00003200', 2, '1000.00', '0.00'], ['00005000', 1, '2500.00', '0.00']]);
  assert.equal(await posted('M-000012'), undefined);
  assert.equal((await publish(DECEMBER)).status, 200);
  assert.deepEqual([(await posted('M-000012')).nbv, (await posted('M-000012')).valueDate], ['1180000.00', '2026-12-31']);
  const sums = await w.db.one(`select count(*)::int as n, sum(apc) as apc, sum(nbv) as nbv from ams_sap_asset where value_type = 'posted'`);
  assert.deepEqual(sums, { n: 11, apc: '44802000.00', nbv: '23017000.00' });
  assert.equal((await page()).next.period, 1);
});
test('a period that is not over, has no such number or no proper amounts is refused', async () => {
  const refused = async (body: object) => (await accounting.post('/periods', { ...JANUARY, ...body })).body.error;
  assert.equal(await refused({}), 'period_not_over');
  assert.equal(await refused({ period: 13 }), 'period_unknown');
  assert.equal(await refused({ year: 'x' }), 'period_unknown');
  assert.equal(await refused({ company: '9999' }), 'period_unknown');
  assert.equal(await refused({ year: 2026, period: 11 }), 'period_too_old');
  await goTo('2027-02-01', '09:00');
  assert.equal(await refused({ amounts: {} }), 'period_amounts');
  assert.equal(await refused({ amounts: { '00001100': '150,000' } }), 'period_amounts');
  assert.equal(await refused({ amounts: { 1100: '150000' } }), 'period_amounts');
  assert.equal((await page()).periods.length, 1);
  assert.match((await readPosted(w.db, JANUARY)).error!, /^period_not_confirmed/);
});
test('confirmed before the run was posted: a difference in every class, and the screens keep December', async () => {
  const view = await confirm(JANUARY);
  assert.equal(view.status, 'ยอดไม่ตรง');
  assert.deepEqual(view.lines[0], { assetClass: '00001100', assets: 1, read: '0.00', confirmed: '150000.00', difference: '-150000.00' });
  assert.equal((await publish(JANUARY)).body.error, 'period_differs');
  assert.equal((await posted('M-000012')).valueDate, '2026-12-31');
});
test('February 3: read again, 14 assets, publish', async () => {
  await goTo('2027-02-03', '14:35');
  const view = await confirm({ company: '1000', year: 2027, period: 1 });               // no amounts: only read again
  assert.deepEqual([view.status, view.run!.readCount, view.run!.changedCount], ['รอเผยแพร่', 14, 14]);
  assert.equal(view.lines.reduce((s, l) => s + Number(l.read), 0), 333500);
  await publish(JANUARY);
  const { publishedAt } = (await page()).periods[0];
  await publish(JANUARY);
  assert.equal((await page()).periods[0].publishedAt, publishedAt, 'pressed twice');
  assert.equal((await posted('M-000012')).nbv, '1160000.00');
  const sums = await w.db.one(`select sum(apc) as apc, sum(nbv) as nbv from ams_sap_asset where value_type = 'posted' and value_date = '2027-01-31'`);
  assert.deepEqual(sums, { apc: '46890000.00', nbv: '24771500.00' });
});
test('confirmed again while SAP is down: the screens keep what they had until the new values are here', async () => {
  await sim('down', { on: true });
  const failed = await confirm(JANUARY);
  assert.deepEqual([failed.status, failed.run!.error!.split(':')[0]], ['รออ่าน', 'sap_unreachable']);
  assert.equal((await posted('M-000012')).valueDate, '2027-01-31');
  assert.equal((await publish(JANUARY)).body.error, 'period_not_read');
  await sim('down', { on: false });

  const wrong = await confirm({ ...JANUARY, amounts: { ...JANUARY.amounts, '00002000': '136999.99' } });
  assert.deepEqual([wrong.status, wrong.lines[1].difference], ['ยอดไม่ตรง', '0.01']);
  assert.equal((await posted('M-000012')).valueDate, '2026-12-31', 'values nobody has checked are not shown');
  assert.equal((await confirm(JANUARY)).status, 'รอเผยแพร่');
  await publish(JANUARY);
  assert.equal((await posted('M-000012')).valueDate, '2027-01-31');
  const trail = await w.db.q(`select row_key, old_value, new_value, changed_by from ams_audit where table_name = 'ams_period' order by changed_at`);
  assert.deepEqual(trail[0], { row_key: '1000 01/2027 00002000', old_value: '137000.00', new_value: '136999.99', changed_by: 'acc.asset' });
});
test('two people confirm at the same moment: the second one replaces the first, nobody gets half of each', async () => {
  const user = (await w.db.one(`select user_id as "userId", name from ams_user where user_id = 'acc.asset'`)) as any;
  const other = { ...JANUARY.amounts, '00005000': '9999' };
  await Promise.all([JANUARY.amounts, other].map(a => confirmPeriod(w.db, user, JANUARY, a)));
  assert.equal((await w.db.one(`select count(*)::int as n from ams_period where fiscal_year = 2027 and period = 1`))!.n, 5);
  await confirm(JANUARY); await publish(JANUARY);
});
test('June: the machine that was sold still has the depreciation of its last month', async () => {
  await goTo('2027-07-05', '09:00');
  const view = await confirm({ company: '1000', year: 2027, period: 6, amounts: amounts('150000', '176000', '35500', '4000', '2500') });
  assert.equal(view.lines.reduce((s, l) => s + Number(l.read), 0), 368000);
  const row = async (no: string) => w.db.one(`select apc, nbv, period_dep from ams_sap_asset
    where asset_no = $1 and sub_no = '0000' and value_type = 'posted' and value_date = '2027-06-30'`, [no]);
  assert.deepEqual(await row('000000200005'), { apc: '0.00', nbv: '0.00', period_dep: '10000.00' });
  assert.equal((await row('000000200012'))!.nbv, '1060000.00');
});
test('amounts below zero are refused, a book value without costs is shown', async t => {
  const sap = process.env.SAP_URL!, proxy = await proxyTo(sap), june = { company: '1000', year: 2027, period: 6 };
  const say = (amounts: Record<string, string>) => {
    proxy.middle = async (asked, pass) => {
      const a = await pass(), { d } = JSON.parse(a.body);
      if (!asked.url.includes('PostedValueSet')) return a;
      const results = d.results.map((r: any) => r.asset_no === '200012' && !Number(r.sub_no) ? { ...r, ...amounts } : r);
      return { ...a, body: JSON.stringify({ d: { ...d, results } }) };
    };
  };
  process.env.SAP_URL = proxy.url;
  t.after(() => { process.env.SAP_URL = sap; proxy.stop(); });
  const before = await w.db.q(`select asset_no, apc, nbv from ams_sap_asset where value_type = 'posted' and value_date = '2027-06-30' order by 1, 2`);
  // nobody has carried the balance forward: only the depreciation of six months is there, and its sum is right
  say({ apc: '0.00', accum_depr: '120000.00', nbv: '-120000.00' });
  const failed = await confirm(june);
  assert.equal(failed.run!.error, 'period_negative: 200012-0');
  assert.equal(MESSAGES.period_negative.includes('AW01N'), true);
  say({ apc: '-100.00', accum_depr: '-200.00', nbv: '100.00' });
  assert.equal((await confirm(june)).run!.error, 'period_negative: 200012-0');
  assert.deepEqual(await w.db.q(`select asset_no, apc, nbv from ams_sap_asset where value_type = 'posted' and value_date = '2027-06-30' order by 1, 2`), before);

  assert.deepEqual([failed.withoutCosts, failed.lines[1].assets], [[], 11]);
  say({ apc: '0.00', accum_depr: '-5000.00', nbv: '5000.00', period_dep: '0.00' });
  const rest = await confirm(june);
  assert.deepEqual([rest.run!.error, rest.withoutCosts, rest.lines[1].assets], [null, ['200012-0'], 11], 'counted, and named');
  proxy.middle = proxy.straight;
  assert.deepEqual((await confirm(june)).withoutCosts, []);
});
test('an asset that is missing when the period is read again becomes zero', async () => {
  await w.db.q(
    `insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                                apc, nbv, period_dep, read_at)
     values ('1000', '000000299999', '0000', '01', 'posted', '2027-06-30', '00002000', 'Posted by mistake',
             100, 90, 10, '2027-07-01T00:00:00Z')`);
  await confirm({ company: '1000', year: 2027, period: 6 });
  const row = await w.db.one(`select apc, nbv, period_dep from ams_sap_asset where asset_no = '000000299999'`);
  assert.deepEqual(row, { apc: '0.00', nbv: '0.00', period_dep: '0.00' });
});
test('only accounting confirms and publishes, the auditor may look', async () => {
  const auditor = await w.as('auditor'), admin = await w.as('ams.admin');
  assert.deepEqual([(await auditor.get('/periods')).status, (await admin.get('/periods')).status], [200, 403]);
  for (const path of ['/periods', '/periods/publish']) assert.equal((await auditor.post(path, JANUARY)).status, 403);
});
