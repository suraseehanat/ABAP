// Pictures of chapter 10: SAP refuses the user of AMS, once at the login and once at the service.
import { see, snap, world } from '../e2e/world.mjs';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();

if (wanted('login')) {
  // A simulated SAP that knows the password "demo", and an AMS that was given another one
  const sap = await world();
  const w = await world('golive', { sap: false, env: { SAP_URL: sap.sapUrl, SAP_PASSWORD: 'other' } });
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await page.setViewportSize({ width: 960, height: 900 });         // narrower than a PC, so that the text can be read in the book
  await button(page, 'อ่านใหม่ทั้งบริษัท');
  await see(page, 'SAP ไม่รับ user ของ AMS');
  const row = await page.locator('ui5-table-row').last().boundingBox();
  await snap(page, 'login', { clip: { x: 0, y: 0, width: 960, height: row.y + row.height + 12 } });
  await w.stop();
  await sap.stop();
}
if (wanted('frozen')) {
  // S_SERVICE was taken away before the round of 15:15
  const w = await world('moved', {
    play: async p => {
      await p.sim('right', { object: 'S_SERVICE', on: false });
      await p.round(p.db, '2027-02-15 15:15');
    },
  });
  const page = await w.open('ams.admin', '/sap/outbox', { device: 'pc' });
  await page.setViewportSize({ width: 960, height: 1200 });
  await see(page, 'งดส่งตั้งแต่');
  const row = await page.locator('ui5-table-row').first().boundingBox();
  await snap(page, 'frozen', { clip: { x: 0, y: 48, width: 960, height: row.y + row.height + 2 - 48 } });
  await w.stop();
}
