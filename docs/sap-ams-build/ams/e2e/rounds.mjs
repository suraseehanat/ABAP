// The page of a round at a desk: what stops the start, who counts instead, what a keeper compares.
//   npx vite build --outDir ../dist-count && AMS_DIST=$PWD/dist-count node e2e/rounds.mjs
import assert from 'node:assert/strict';
import { AREAS, button, counting, NO, phone, shoot } from './count-kit.mjs';
import { run, see, snap, tap, world } from './world.mjs';

const during = async (w, test) => { try { await test(w); } finally { await w.stop(); } };
/** A round that has not started yet. */
async function ready(areas) {
  const w = await world('golive', { sap: false }), acc = await w.as('acc.asset');
  assert.deepEqual((await acc.post('/rounds', { plant: '1000', areas })).body, { roundNo: NO });
  return Object.assign(w, { acc });
}
/** The follow-up of the count, in which the keeper of the office is the holder of the lost notebook. */
const his = () => world('followup', {
  play: async ({ db }) => {
    await db.q(`update ams_user set employee_no = '10000099' where user_id = 'office.keeper'`);
    await db.q(`update ams_count_expected set holder_no = '10000099' where item_id = 'M-000045'`);
  },
});
/** Chooses one more counter for an area in an open form. */
async function choose(page, area, name) {
  await page.locator(`ui5-multi-combobox[accessible-name="คนนับ ${area}"] input`).click();
  await page.keyboard.type(name);
  await page.keyboard.press('Enter');
  await page.waitForTimeout(150);
  await page.keyboard.press('Tab');
}
const ticks = page => page.locator('.count-area-form > ui5-checkbox')
  .evaluateAll(all => all.map(c => [c.accessibleName.split(' ')[1], c.checked])).then(Object.fromEntries);

await run({
  'things outside the areas stop the start, and the form knows what was left out': async () =>
    during(await ready(AREAS.filter(a => a.location !== 'OFFICE')), async w => {
      const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
      await button(page, 'เริ่มนับ');
      await see(page, 'มีของอยู่นอกพื้นที่ที่เลือก');
      await see(page, 'อยู่นอกพื้นที่ที่เลือก 54 ชิ้น');
      await see(page, 'เก้าอี้สำนักงาน (OFFICE) 50 ชิ้น');
      await see(page, 'โน้ตบุ๊ก 14 นิ้ว (OFFICE)');
      await snap(page, 'pc-outside');
      await button(page, 'แก้พื้นที่และคนนับ');
      await see(page, 'OFFICE 54 ชิ้น');
      await snap(page, 'pc-left-out');
      const { OFFICE, ...others } = await ticks(page);
      assert.equal(OFFICE, false);
      assert.ok(['WELD', 'PRESS', 'PAINT'].every(l => others[l]), JSON.stringify(others));
      await page.locator('ui5-checkbox[accessible-name="นับพื้นที่ OFFICE"]').click();
      await choose(page, 'OFFICE', 'คนนับ ค');
      await button(page, 'บันทึก');
      await page.getByText('อยู่นอกพื้นที่ที่เลือก').first().waitFor({ state: 'hidden' });
      await button(page, 'เริ่มนับ');
      await see(page, 'ต้องนับ 61 ชิ้น');
    }),
  'a round for the wrong plant is deleted': async () => during(await ready(AREAS), async w => {
    const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
    await button(page, 'ลบรอบ');
    await see(page, 'รอบนี้ยังไม่เริ่มนับ จึงลบได้'); await snap(page, 'pc-delete');
    await button(page, 'กลับ');
    assert.equal((await w.acc.get(`/rounds/${NO}`)).status, 200);
    const small = await w.open('acc.asset', `/rounds/${NO}`);
    await see(small, 'ผลตามพื้นที่'); await snap(small, 'phone-ready');
    await button(page, 'ลบรอบ');
    await page.locator('ui5-dialog ui5-button[design="Emphasized"]').click();
    await see(page, 'ยังไม่เคยตรวจนับ');
    assert.equal(new URL(page.url()).pathname, '/rounds');
    assert.equal((await w.acc.get(`/rounds/${NO}`)).status, 404);
  }),
  'a counter is ill: another one joins after the start, and who has counted stays': async () =>
    during(await counting(), async w => {
      const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
      const change = async () => {
        const row = page.locator('ui5-table-row').filter({ hasText: /^WELD/ });
        await row.getByText('เปลี่ยนคนนับ').click();
        await see(page, 'คนนับของ WELD');
      };
      await see(page, 'ผลตามพื้นที่'); await snap(page, 'pc-counting-now');
      await change(); await choose(page, 'WELD', 'คนนับ ค'); await snap(page, 'pc-counters');
      await button(page, 'บันทึก');
      await see(page, 'คนนับ ก, คนนับ ข, คนนับ ค');

      const c = await phone(w, 'count.c', `/count/${NO}/WELD`);          // he is let in at once
      await tap(c, 'W-01'); await see(c, 'WELD / W-01');
      await c.waitForTimeout(500);                    // his phone says that it is there
      await change();
      await page.locator('ui5-multi-combobox[accessible-name="คนนับ WELD"] input').click();
      for (let n = 0; n < 2; n++) await page.keyboard.press('Backspace');  // the last name
      await button(page, 'บันทึก');
      await see(page, 'ต้องอยู่ในรายชื่อต่อ คนนับ ค'); await snap(page, 'pc-counter-stays');
      await button(page, 'กลับ');
      const { counters } = (await w.round()).areas.find(a => a.location === 'WELD');
      assert.deepEqual(counters.toSorted(), ['count.a', 'count.b', 'count.c']);
    }),
  'somebody who has counted has left the company: the area still gets another counter': async () => {
    const play = async ({ db }) => {
      await db.q(`update ams_user set active = false where user_id = 'count.b'`);
      await db.q(`insert into ams_count_phone values ($1, 'WELD', gen_random_uuid(), 'count.b', 0, false, now())`, [NO]);
    };
    await during(await world('counting', { play }), async w => {
      const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
      await page.locator('ui5-table-row').filter({ hasText: /^WELD/ }).getByText('เปลี่ยนคนนับ').click();
      await see(page, 'คนที่นับไปแล้วเอาออกไม่ได้');
      await choose(page, 'WELD', 'คนนับ ค'); await snap(page, 'pc-counter-left');
      await button(page, 'บันทึก');
      await see(page, 'คนนับ ก, คนนับ ค, คนนับ ข');
    });
  },
  'everybody has pressed and a photo is missing: accounting does not read that somebody has to press': async () => {
    const play = ({ db }) => db.q(
      `insert into ams_count_phone values ($1, 'PAINT', gen_random_uuid(), 'count.a', 1, true, now())`, [NO]);
    await during(await world('painting', { play }), async w => {
      const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
      await see(page, 'ครบแล้ว รอโทรศัพท์ส่งให้ครบ · คนนับ ก ยังไม่ได้ส่ง 1 รายการ'); await snap(page, 'pc-only-data');
    });
  },
  'the photo of the holder stands beside the serial number it has to show': async () =>
    during(await world('followup'), async w => {
      const holder = await phone(w, 'staff.074', '/count');
      await see(holder, 'ไม่มีใครเจอของที่คุณถืออยู่');
      await shoot(holder); await see(holder, 'ส่งแล้ว 1 รูป');
      const keeper = await w.open('office.keeper', `/rounds/${NO}`, { device: 'pc' });
      await tap(keeper, 'โน้ตบุ๊ก 14 นิ้ว');
      await see(keeper, 'รูปถูกต้อง บันทึกว่าเจอ'); await snap(keeper, 'pc-photo-serial');
      await keeper.locator('.count-follow').getByText('NB14-2606-815').waitFor({ timeout: 1000 });
    }),
  'the keeper holds the thing himself: his own photo is no proof': async () => during(await his(), async w => {
    const page = await phone(w, 'office.keeper', '/count');
    await see(page, 'ไม่มีใครเจอของที่คุณถืออยู่');
    await shoot(page); await see(page, 'ส่งแล้ว 1 รูป');
    await page.goto(`${w.url}/rounds/${NO}`);
    await tap(page, 'โน้ตบุ๊ก 14 นิ้ว');
    await see(page, 'รูปนี้คุณเป็นคนส่งเอง'); await snap(page, 'phone-own-photo');
    assert.equal(await page.getByText('รูปถูกต้อง บันทึกว่าเจอ').count(), 0);
    await see(page, 'ยืนยันด้วยเอกสาร');
  }),
  'a narrow window: the row of the sum has no name without a value': async () =>
    during(await world('followup'), async w => {
      const page = await w.open('acc.asset', `/rounds/${NO}`, { device: 'pc' });
      await see(page, 'ผลตามพื้นที่');
      const last = name => page.locator('ui5-table-row').filter({ hasText: new RegExp(`^${name}`) })
        .last().getByText('การนับและลายเซ็น');
      await page.setViewportSize({ width: 1080, height: 900 });
      await page.waitForTimeout(500);
      await tap(page, 'รวม'); await snap(page, 'pc-narrow');
      assert.equal(await last('WELD').isVisible(), true);
      assert.equal(await last('รวม').isVisible(), false);
    }),
});
