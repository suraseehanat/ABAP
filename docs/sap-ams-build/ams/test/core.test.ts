import assert from 'node:assert/strict';
import { execFileSync, spawnSync } from 'node:child_process';
import { scryptSync } from 'node:crypto';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { setNow, today } from '../server/clock.ts';
import { changeItem, findItems, itemRow, toItem } from '../server/items.ts';
import { hashPassword, loadUser, login } from '../server/auth.ts';
import { migrate, openDb, type Db } from '../server/db.ts';
import { enqueue } from '../server/outbox.ts';
import { seed } from '../story/seed.ts';
import { world } from './world.ts';

let w: Awaited<ReturnType<typeof world>>;
before(async () => { w = await world([{ method: 'GET', path: '/api/accounts', who: ['บัญชีสินทรัพย์'], run: async () => ({ ok: true }) }]); });
after(() => w.stop());

test('the day changes at midnight in Thailand', () => {
  assert.equal(today(new Date('2026-12-31T22:00:00Z')), '2027-01-01');
});
test('62 items stand in AMS at the start and every one has a SAP number', async () => {
  const rows = await findItems(w.db);
  assert.equal(rows.length, 62);
  assert.ok(rows.every(r => r.asset_no));
});
test('a route opens only for its role, and nobody gets in without a login', async () => {
  assert.equal((await (await w.as('acc.asset')).get('/accounts')).status, 200);
  assert.equal((await (await w.as('weld.keeper')).get('/accounts')).body.error, 'no_right');
  assert.equal((await fetch(w.url + '/api/accounts')).status, 401);
});
test('a user without a password of AMS cannot log on here with any word', async () => {
  await w.db.q(`update ams_user set password_hash = null where user_id = 'auditor'`);
  for (const word of ['', 'demo', 'no such user', 'null']) assert.equal(await login(w.db, 'auditor', word), null, word);
});
test('a password typed into the table as it is lets nobody in, and it is no breakdown either', async () => {
  for (const typed of ['demo', 'demo:demo']) {
    await w.db.q(`update ams_user set password_hash = $1 where user_id = 'auditor'`, [typed]);
    const { status, body } = await (await w.as('auditor')).post('/login', { userId: 'auditor', password: 'demo' });
    assert.deepEqual([status, body.error], [401, 'login_failed'], typed);
  }
});
test('a password costs as much as OWASP asks for scrypt with this memory', async () => {
  const slow = scryptSync('demo', 'aa', 32, { N: 16384, r: 8, p: 5 }).toString('hex');
  assert.equal(await hashPassword('demo', 'aa'), `aa:${slow}`);
});
test('a login clears away the sessions that are over', async () => {
  const count = async () => (await w.db.q('select 1 from ams_session')).length;
  await w.as('press.keeper');
  assert.ok(await count() > 1);
  setNow('2027-01-12T08:00:00+07:00');
  await w.as('acc.asset');
  assert.equal(await count(), 1);
  setNow('2027-01-11T08:00:00+07:00');
});
test('whoever logs off cannot go on with the old cookie', async () => {
  const user = await w.as('acc.asset');
  assert.equal((await user.get('/me')).body.name, 'บัญชีสินทรัพย์');
  await user.post('/logout');
  assert.equal((await user.get('/me')).body.error, 'login_needed');
});
test('a body that is no object is refused before anybody reads it', async () => {
  const post = async (body: string) => (await fetch(w.url + '/api/login', {
    method: 'POST', body, headers: { 'x-ams': '1', 'content-type': 'application/json' } })).json();
  for (const body of ['null', '5', '{']) assert.deepEqual(await post(body), { error: 'bad_json' }, body);
});
test('the pages were never built: the browser says which command is missing', () => {
  const env = { ...process.env, AMS_DIST: join(tmpdir(), 'ams-no-pages') };
  const said = execFileSync('node', ['--input-type=module', '-e', `
    const { createServer } = await import('${import.meta.dirname}/../server/http.ts');
    const server = createServer({}, []).listen(0, '127.0.0.1', async () => {
      const ask = async path => { const r = await fetch('http://127.0.0.1:' + server.address().port + path); return [r.status, await r.text()]; };
      console.log(JSON.stringify([await ask('/'), await ask('/items'), await ask('/no.js')])); server.close(); server.closeAllConnections();
    });`], { env, encoding: 'utf8' });
  const [first, page, file] = JSON.parse(said);
  assert.match(first.join(' '), /^503 .*npm run build/);
  assert.deepEqual(page, first, 'every address of the app');
  assert.deepEqual(file, [404, '{"error":"no_such_address"}']);
});
test('a tx inside a tx can fail alone', async () => {
  const add = (db: Db, room: string) => db.q(`insert into ams_room values ('1000', 'WELD', $1)`, [room]);
  await w.db.tx(async t => {
    await add(t, 'W-08');
    await t.tx(async part => { await add(part, 'W-09'); await add(part, 'W-09'); }).catch(() => { });      // twice the same
    await add(t, 'W-10');
  });
  const rooms = await w.db.q(`select room from ams_room where location = 'WELD' order by 1`);
  assert.deepEqual(rooms.map(r => r.room), ['W-01', 'W-02', 'W-08', 'W-10']);
});
const only = { skip: !process.env.TEST_DATABASE_URL && 'needs TEST_DATABASE_URL' };
test('PostgreSQL is started again: AMS goes on with a new connection', only, async () => {
  const end = 'select pg_terminate_backend(pid) from pg_stat_activity where pid <> pg_backend_pid() and datname = current_database()';
  const other = await openDb(process.env.TEST_DATABASE_URL);
  await other.q('select 1');
  await w.db.q(end);                                  // the idle connection of other
  await new Promise(ok => setTimeout(ok, 100));
  await assert.rejects(other.tx(async t => { await w.db.q(end); await new Promise(ok => setTimeout(ok, 100)); await t.q('select 1'); }));
  assert.equal((await other.q('select 1')).length, 1);
  await other.close();
});
test('someone from another area gets the name and the keeper, nothing else', async () => {
  const row = (await itemRow(w.db, 'M-000012'))!;
  const other = toItem(row, (await loadUser(w.db, 'office.keeper'))!);
  assert.deepEqual(Object.keys(other).filter(k => other[k as keyof typeof other] != null).sort(), ['itemId', 'keeper', 'location', 'name', 'plant', 'status', 'tagNo']);
  assert.equal(toItem(row, (await loadUser(w.db, 'weld.keeper'))!).serialNo, 'SW35-2611-078');
});
test('a changed field leaves an audit line, an unchanged one does not', async () => {
  await changeItem(w.db, 'M-000012', { name: 'เครื่องเชื่อมจุด 35 kVA', room: 'W-02' }, 'weld.keeper');
  const lines = await w.db.q(`select field, old_value, new_value from ams_audit where row_key = 'M-000012'`);
  assert.deepEqual(lines, [{ field: 'room', old_value: 'W-01', new_value: 'W-02' }]);
});
test('history cannot be rewritten', async () => {
  await assert.rejects(w.db.q(`update ams_move set moved_on = '2027-01-01'`), /keeps history/);
});
test('a second message of the same day replaces the waiting one and keeps its fields', async () => {
  const move = { kind: 'ย้ายและส่งมอบ' as const, itemId: 'M-000007', effectiveOn: '2027-01-11' };
  await enqueue(w.db, { ...move, payload: { location: 'PRESS', room: 'P-02' } });
  await enqueue(w.db, { ...move, payload: { holder_no: '10000061' } });
  const rows = await w.db.q('select status, payload from ams_outbox order by message_id');
  assert.deepEqual(rows.map(r => r.status), ['ยกเลิก', 'รอส่ง']);
  assert.deepEqual(rows[1].payload, { location: 'PRESS', room: 'P-02', holder_no: '10000061' });
});
test('chairs share one number, so their places are not sent', async () => {
  assert.equal(await enqueue(w.db, { kind: 'ย้ายและส่งมอบ', itemId: 'M-000101', effectiveOn: '2027-01-11', payload: { room: 'B-201' } }), null);
});

test('the sample company never starts against an SAP on another computer', async () => {
  const start = (more: Record<string, string>) => spawnSync('node', ['server/index.ts'], {
    cwd: join(import.meta.dirname, '..'), encoding: 'utf8', timeout: 60_000,
    env: { ...process.env, DATABASE_URL: '', SAP_URL: 'https://sap.example.com', ...more } });
  const byScene = start({ AMS_SCENE: 'golive' });
  assert.equal(byScene.status, 1);
  assert.match(byScene.stderr, /sample company, and SAP_URL names https:\/\/sap\.example\.com/);
  // a folder that npm run demo has filled says so itself, also without AMS_SCENE
  const AMS_DATA = mkdtempSync(join(tmpdir(), 'ams-sample-')), db = await openDb('', AMS_DATA);
  await migrate(db);
  await seed(db);
  await db.close();
  assert.equal(start({ AMS_DATA }).status, 1);
  rmSync(AMS_DATA, { recursive: true });
});
