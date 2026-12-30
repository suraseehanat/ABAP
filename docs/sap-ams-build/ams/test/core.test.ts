import assert from 'node:assert/strict';
import { after, before, test } from 'node:test';
import { today } from '../server/clock.ts';
import { changeItem, findItems, itemRow, toItem } from '../server/items.ts';
import { loadUser } from '../server/auth.ts';
import { enqueue } from '../server/outbox.ts';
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
