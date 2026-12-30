// Pictures of chapter 06: what AMS shows when the role of AMSRFC01 is not wide enough.
import { see, snap, world } from '../e2e/world.mjs';

const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);

/** The role was made from what the company had in January. On 10.02.2027 accounting creates the first asset of
 *  class 4000, and the reading of the next morning fails. */
const newClass = async p => {
  await p.sim('right', { object: 'A_S_ANLKL', asset_class: '00004000', on: false });
  await p.morning(p.db, '2027-02-11').catch(() => { });          // the run has written down why it failed
  p.at('2027-02-11 08:30');
};
if (wanted('runs')) {
  const w = await world('january', { play: newClass });
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await page.setViewportSize({ width: 1060, height: 900 });
  await see(page, '00004000');
  await w.sim('right', { object: 'A_S_ANLKL', on: true });       // the role is repaired
  await button(page, 'อ่านใหม่ทั้งบริษัท');
  await see(page, 'อ่านเมื่อ 11.02.2027');
  const row = await page.locator('ui5-table-row').nth(4).boundingBox();
  await snap(page, 'runs', { clip: { x: 0, y: 48, width: 1060, height: row.y + row.height - 48 } });
  await w.stop();
}

/** The role lets AMS read but not change. The simulated SAP takes both away together, so the right comes back
 *  before the page asks SAP for the value of today. */
const readOnly = async p => {
  await p.sim('right', { object: 'A_S_ANLKL', asset_class: '00002000', on: false });
  await p.round(p.db, '2027-02-15 15:15');
  await p.sim('right', { object: 'A_S_ANLKL', on: true });
};
if (wanted('change')) {
  const w = await world('moved', { play: readOnly });
  const page = await w.open('ams.admin', '/sap/outbox/3', { device: 'pc' });
  await page.setViewportSize({ width: 900, height: 900 });
  await see(page, 'AA 048');
  await snap(page, 'change', { clip: { x: 0, y: 48, width: 900, height: 500 } });
  await w.stop();
}
