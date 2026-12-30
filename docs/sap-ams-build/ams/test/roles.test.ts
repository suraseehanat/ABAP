// The rights of ops/roles.sql on a real PostgreSQL: AMS can play its whole year with them, and nothing else.
// PGlite has only one user, so this test needs TEST_DATABASE_URL with a user who may create roles.
import assert from 'node:assert/strict';
import { spawn, type ChildProcess } from 'node:child_process';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { after, before, test } from 'node:test';
import { loadUser } from '../server/auth.ts';
import { changeCounters, deleteRound, openRound } from '../server/count.ts';
import { openDb, type Db } from '../server/db.ts';
import { play } from '../story/scenes.ts';
import { world } from './world.ts';

const url = process.env.TEST_DATABASE_URL, ROOT = join(import.meta.dirname, '..');
const only = { skip: !url && 'needs TEST_DATABASE_URL' };
let sapProcess: ChildProcess, w: Awaited<ReturnType<typeof world>>, web: Db, reader: Db;
const as = (role: string) => openDb(`${url}?options=${encodeURIComponent(`-c role=${role}`)}`);

before(async () => {
  if (!url) return;
  sapProcess = spawn('node', ['mock-sap/server.mjs'], { cwd: ROOT, env: { ...process.env, SAP_PORT: '0' } });
  const port = await new Promise(ok =>
    sapProcess.stdout!.on('data', d => ok(/simulated SAP on (\d+)/.exec(String(d))?.[1])));
  process.env.SAP_URL = `http://127.0.0.1:${port}`;
  w = await world();
  for (const role of ['ams_web', 'ams_reader'])
    if (!await w.db.one('select 1 from pg_roles where rolname = $1', [role])) await w.db.q(`create role ${role} login`);
  await w.db.q(await readFile(join(ROOT, 'ops/roles.sql'), 'utf8'));
  web = await as('ams_web');
  reader = await as('ams_reader');
});
after(async () => {
  if (!url) return;
  sapProcess.kill();
  await Promise.all([web.close(), reader.close()]);
  await w.stop();
});

const FORBIDDEN = [
  `update ams_user_role set role = 'บัญชีสินทรัพย์'`, `insert into ams_user (user_id, name) values ('x', 'x')`,
  `update ams_user set password_hash = null`, `update ams_move set moved_on = '2027-01-01'`, 'delete from ams_audit',
  `update ams_count_line set result = 'ตรง'`, 'delete from ams_item', `update ams_item set item_id = 'M-9'`,
  'delete from ams_outbox', 'delete from ams_count_expected', `update ams_sap_link set asset_no = '000000000001'`, 'drop table ams_file', 'create table x (y int)',
];
test('AMS cannot give rights, rewrite history or change tables', only, async () => {
  for (const sql of FORBIDDEN) await assert.rejects(web.q(sql), /permission denied|must be owner/, sql);
});
test('AMS can do all its work: the whole year of the story, from the first reading to the queue in December', only, async () => {
  // what the story does by hand, because it has no page: goods
  // received, another SAP number, the next request number
  await w.db.q('grant insert on ams_item, ams_sap_link to ams_web; grant update on sequence ams_request_no to ams_web');
  await play(web, 'closed-sent', 'golive');
  const queue = await web.q(
    `select status, count(*)::int as n from ams_outbox where effective_on >= '2027-11-25' group by 1 order by 2`);
  assert.deepEqual(queue.map(r => r.n), [1, 1, 11]);
  // what the story does not need: a round with other counters, and then no round at all
  const accounting = (await loadUser(web, 'acc.asset'))!;
  const no = await openRound(web, accounting, { plant: '1100', areas: [{ location: 'WH01', counters: ['count.a'] }] });
  await changeCounters(web, accounting, no, 'WH01', ['count.b']);
  await deleteRound(web, accounting, no);
});
test('reports read everything but passwords and logins', only, async () => {
  assert.equal((await reader.one('select count(*)::int as n from ams_count_last'))!.n, 62);
  assert.equal((await reader.q('select name from ams_user')).length, 16);
  for (const sql of ['select password_hash from ams_user', 'select * from ams_session', `update ams_item set name = 'x'`])
    await assert.rejects(reader.q(sql), /permission denied/, sql);
});
