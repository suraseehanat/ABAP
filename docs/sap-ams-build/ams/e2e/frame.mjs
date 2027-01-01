// What all pages share: the bar that stays when a page falls, buttons for a thumb, the day in Thailand.
import assert from 'node:assert/strict';
import { button, login, logout } from './count-kit.mjs';
import { run, see, snap, tap, world } from './world.mjs';

const during = async (w, test) => { try { await test(w); } finally { await w.stop(); } };
const fits = async page => assert.ok(
  await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), 'wider than the screen: ' + page.url());
/** Every button on the screen that is smaller than 44 pixels. */
const small = page => page.locator('ui5-button, ui5-segmented-button-item').evaluateAll(all => all
  .map(b => ({ text: b.textContent.trim() || b.tooltip, ...b.getBoundingClientRect().toJSON() }))
  .filter(b => b.height && (b.height < 44 || b.width < 44))
  .map(b => `${b.text} ${Math.round(b.width)} x ${Math.round(b.height)}`));

const MOVE = encodeURIComponent('ย้ายที่'), FILES = encodeURIComponent('รูปและเอกสาร');
/** The pages people open in the hall, each with a text that is there when it is ready. */
const HALL = {
  'weld.keeper': [
    ['/', 'งานของฉัน'], ['/items', '3 ชิ้น'],
    ['/items/M-000012', 'สำเนาจาก SAP'], [`/items/M-000012?tab=${FILES}`, 'ถ่ายรูป'],
    ['/scan', 'เปิด'], ['/labels', 'จองเลขใหม่'], ['/labels/reprint', 'ค้นหา'], ['/requests', 'ที่ฉันขอ'],
    [`/requests/new?item=M-000012&type=${MOVE}`, 'ย้ายไปที่'], ['/receipts', 'RQ-2027-0015'],
    ['/receipts?no=RQ-2027-0015', 'วันนี้คือ'], ['/conflicts', 'SAP'],
  ],
  'count.a': [['/count', 'โหลดใหม่'], ['/count/CR-2027-01/WELD?room=W-01', 'เปลี่ยนห้อง']],
};
/** Opens the pages of one user on a phone. Gives back what is too small on them. */
async function buttons(w, user) {
  const page = await w.open(user, '/'), found = [];
  for (const [path, text] of HALL[user]) {
    await page.goto(w.url + path);
    await see(page, text);
    await page.waitForTimeout(400);
    await fits(page);
    await snap(page, 'thumb-' + path.replace(/\W+/g, '-'), { fullPage: true });
    found.push(...(await small(page)).map(b => `${decodeURIComponent(path)}: ${b}`));
  }
  return found;
}

await run({
  'phone: a page that throws leaves the bar': async () => during(await world('golive'), async w => {
    const page = await w.open('weld.keeper', '/items');
    await see(page, '2 ชิ้น');
    await page.route('**/api/todo', r => r.fulfill({ json: {} }));    // not the list the page expects
    await page.getByRole('button', { name: 'งานของฉัน' }).click();
    await see(page, 'เปิดหน้านี้ไม่ได้'); await see(page, 'แจ้งผู้ดูแลระบบ AMS');
    await fits(page); await snap(page, 'fallen');
    assert.equal(await page.locator('.shell h1').textContent(), 'งานของฉัน');
    await page.getByRole('button', { name: 'สแกนป้าย' }).click();     // the other pages still work
    await see(page, 'เลขป้าย');
    await page.goBack(); await see(page, 'เปิดหน้านี้ไม่ได้');
    await page.unroute('**/api/todo');
    await tap(page, 'เปิดหน้านี้ใหม่'); await see(page, 'ไม่มีงานค้าง');
  }),
  'phone: the session ends while a dialog is open, and what was typed is still there': async () =>
    during(await world('golive'), async w => {
      const page = await w.open('weld.keeper', '/items/M-000012');
      await tap(page, 'แก้ข้อมูล');
      const name = page.locator('#name input');
      await name.fill('เครื่องเชื่อมจุด ใหม่');
      await page.context().clearCookies();
      await button(page, 'บันทึก');
      await see(page, 'ล็อกอินใหม่'); await snap(page, 'login-over-dialog');
      await button(page, 'ไว้ทีหลัง');
      await button(page, 'บันทึก');                    // no, better now
      await login(page, 'weld.keeper');
      await page.locator('#p').waitFor({ state: 'detached' });
      assert.equal(await name.inputValue(), 'เครื่องเชื่อมจุด ใหม่');
      await button(page, 'บันทึก');
      await name.waitFor({ state: 'detached' });
      await see(page, 'เครื่องเชื่อมจุด ใหม่');
      assert.equal(await page.getByText('หมดเวลาล็อกอินแล้ว').count(), 0);
    }),
  'phone: whoever logs on after somebody else starts on the first page': async () =>
    during(await world('golive'), async w => {
      const page = await w.open('acc.asset', '/sap/values');
      await see(page, 'มูลค่า');
      await logout(page);
      await login(page, 'weld.keeper');
      await see(page, 'งานของฉัน');
      assert.equal(new URL(page.url()).pathname, '/');
      assert.equal(await page.getByText('บทบาทของคุณเปิดหน้านี้ไม่ได้').count(), 0);
    }),
  'phone: too many people log on at once, and nobody thinks his password is wrong': async () =>
    during(await world('golive'), async w => {
      const page = await w.open('', '/');
      const nginx = { status: 429, contentType: 'text/html', body: '<h1>429</h1>' };
      await page.route('**/api/login', route => route.fulfill(nginx));
      await login(page, 'weld.keeper');
      await see(page, 'พร้อมกัน'); await snap(page, 'login-too-many');
      assert.equal(await page.getByText('ระบบมีปัญหา').count(), 0);
      await page.unroute('**/api/login');
      await button(page, 'เข้าสู่ระบบ'); await see(page, 'งานของฉัน');
    }),
  'phone: every button in the hall is big enough for a thumb': async () => {
    let found = [];
    for (const [scene, user] of [['approved', 'weld.keeper'], ['counting', 'count.a']])
      await during(await world(scene), async w => { found = [...found, ...await buttons(w, user)]; });
    assert.deepEqual(found, []);
  },
  // before 07:00 in Thailand it is still yesterday in UTC, and the server sends UTC
  'PC: what happened early in the morning has the right date': async () => during(await world('sent', {
    play: async ({ db }) => {
      await db.q(`update ams_outbox set sent_at = '2027-02-14T23:00:00Z' where status = 'ส่งแล้ว'`);
      await db.q(`update ams_tag_print set printed_at = '2027-02-10T17:00:00Z'
                  where tag_no = 'TC-MC-0012'`);
      await db.q(`insert into ams_count_round (round_no, plant, status, opened_by, opened_at, closed_at)
                  values ('CR-2027-00', '1000', 'ปิดแล้ว', 'acc.asset',
                          '2027-02-08T16:59:00Z', '2027-02-09T23:59:00Z')`);
    },
  }), async w => {
    const accounting = await w.open('acc.asset', '/rounds', { device: 'pc' });
    const round = accounting.getByRole('row').filter({ hasText: 'CR-2027-00' });
    for (const day of ['08.02.2027', '10.02.2027'])
      await round.filter({ hasText: day }).waitFor({ timeout: 5000 });
    const keeper = await w.open('weld.keeper', '/labels', { device: 'pc' });
    await tap(keeper, 'พิมพ์แล้ว'); await see(keeper, 'ใบที่ 1 11.02.2027');
    await keeper.goto(w.url + '/requests'); await see(keeper, 'RQ-2027-0015');
    await see(keeper, '15.02.2027');
    assert.equal(await keeper.getByText('14.02.2027').count(), 0);
  }),
});
