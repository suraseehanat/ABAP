// Pictures of chapter 19: a round of the sender, the morning after SAP has refused the login,
// the freeze for the closing of a year, and a room that does not agree with SAP.
import { see, snap, world } from '../e2e/world.mjs';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
const part = (height, width = 390) => ({ clip: { x: 0, y: 0, width, height } });
const dialog = async (page, name) => {
  await page.waitForTimeout(600);                     // it opens slowly
  await snap(page, name, { clip: await page.locator('ui5-dialog[open]').boundingBox() });
};
const MACHINE = { asset: '200012-0' };

/** Two serial numbers are corrected at 15:12, as the page of a machine does it. Somebody has 200012-0 open in AS02. */
async function lockedRound(p) {
  const [{ changeItem }, { enqueue }] = await Promise.all([import('../server/items.ts'), import('../server/outbox.ts')]);
  p.at('2027-02-15 15:12');
  for (const [itemId, serial] of [['M-000012', 'SW35-2611-078A'], ['M-000014', 'AC15-2701-052A']]) await p.db.tx(async t => {
    await changeItem(t, itemId, { serial_no: serial }, 'weld.keeper');
    await enqueue(t, { kind: 'เลขป้ายและ serial number', itemId, effectiveOn: '2027-02-15', payload: { serial_no: serial } });
  });
  await p.sim('lock', { ...MACHINE, user: 'AAUSER01' });
  await p.round(p.db, '2027-02-15 15:15');
}
/** AMS was off over night, and in the meantime AMSRFC01 has got another password. */
async function refusedLogin(p) {
  await lockedRound(p);
  await p.sim('unlock', MACHINE);
  const { tick } = await import('../server/jobs/scheduler.ts');
  p.at('2027-02-16 07:40');
  process.env.SAP_PASSWORD = 'other';
  await tick(p.db);
  delete process.env.SAP_PASSWORD;
}
async function closing(p) {
  const { addFreeze } = await import('../server/freezes.ts');
  p.at('2027-01-14 18:00');
  await addFreeze(p.db, 'ปิดปี', null);
  p.at('2027-01-15 16:00');
}

if (wanted('queue')) {
  const w = await world('moved', { play: lockedRound });
  const page = await w.open('ams.admin', '/sap/outbox?from=2027-02-15', { device: 'pc' });
  await page.setViewportSize({ width: 1100, height: 1000 });
  await see(page, 'ของเลขเดียวกันก่อน');
  await snap(page, 'queue', { clip: await page.locator('section.queue').last().boundingBox() });
  await w.stop();
}
if (wanted('year')) {
  const w = await world('firstread', { play: closing });
  const page = await w.open('ams.admin', '/sap/outbox', { device: 'pc' });
  await button(page, 'เพิ่มช่วงงดส่ง');
  const starts = page.locator('#starts').locator('input').first();
  await starts.fill('02.02.2027 19:45');              // the depreciation run of January starts at 20:00
  await starts.blur();
  await dialog(page, 'year-add');
  await page.keyboard.press('Escape');
  await page.waitForTimeout(500);
  await button(page, 'ปลดงดส่ง');
  await see(page, 'บัญชีปิดปี 2026 แล้ว');
  await dialog(page, 'year-release');
  await w.stop();
}
if (wanted('conflict')) {
  const w = await world('conflict', { play: async p => { p.at('2027-03-02 09:20'); } });
  const page = await w.open('weld.keeper', '/conflicts', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
  await page.setViewportSize({ width: 390, height: 700 });
  await page.getByText('ที่ตั้งของเครื่องเชื่อมจุด 35 kVA').click();
  await see(page, 'มีคนแก้ใน SAP เดิมเป็น W-02');
  await page.waitForTimeout(400);
  await snap(page, 'conflict-asked', part(700));
  await page.getByRole('radio', { name: 'อยู่ที่ WELD / W-02' }).click();
  await button(page, 'สแกนป้าย');
  await see(page, 'ผลที่ไปดูมา');
  await page.mouse.move(2, 400);                      // otherwise it stands on a button, which turns grey
  await page.waitForTimeout(400);
  await snap(page, 'conflict-seen', { fullPage: true });
  await button(page, 'AMS ถูก ส่งเข้า SAP');
  await see(page, 'ตัดสินว่า AMS ถูก');
  await page.waitForTimeout(400);
  await snap(page, 'conflict-decided', part(700));
  await w.stop();
}
// the last one: after a refused login this program does not ask SAP any more
if (wanted('morning')) {
  const w = await world('moved', { play: refusedLogin });
  const page = await w.open('ams.admin', '/');
  await see(page, 'อ่านจาก SAP ไม่สำเร็จ');
  await snap(page, 'morning-home', part(376));
  await page.goto(w.url + '/sap/outbox');
  await see(page, 'งดส่งตั้งแต่');
  await snap(page, 'morning-queue', part(376));
  await w.stop();
}
process.exit(0);
