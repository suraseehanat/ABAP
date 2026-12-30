// Pictures of chapter 03: what accounting and the administrator see after a reading.
import { see, snap, world } from '../e2e/world.mjs';

/** Narrower than a PC screen, so that the text can be read in the book. */
const narrow = (page, width) => page.setViewportSize({ width, height: 900 });
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();

/** The role of AMSRFC01 lacks one asset class. */
const noRight = p => p.sim('right', { object: 'A_S_ANLKL', asset_class: '00003200', on: false });
/** The copy knows five assets that SAP does not send any more. */
const gone = p => p.db.q(`
  insert into ams_sap_asset (company_code, asset_no, sub_no, area, value_type, value_date, asset_class, description,
                             apc, nbv, read_at)
  select '1000', lpad((299000 + n)::text, 12, '0'), '0000', '01', 'plan', '2027-12-31', '00002000', 'Test machine ' || n,
         1000, 900, max(read_at)
  from ams_sap_asset, generate_series(1, 5) n where value_type = 'plan' group by n`);

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);

if (wanted('events')) {
  const w = await world('january');
  const page = await w.open('acc.asset', '/sap/events?from=2027-01-21', { device: 'pc' });
  await narrow(page, 1180);
  await see(page, 'มาจาก 200015-0');
  const card = await page.locator('section.card, .card').last().boundingBox();
  // without the last column, which is empty here
  await snap(page, 'events', { clip: { x: 16, y: card.y, width: 960, height: card.height } });
  await w.stop();
}
if (wanted('refused')) {
  const w = await world('january', { play: noRight });
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await narrow(page, 1060);
  await button(page, 'อ่านใหม่ทั้งบริษัท');
  await see(page, 'AMSRFC01 ขาดสิทธิ์อ่านบางกลุ่ม');
  const row = await page.locator('ui5-table-row').nth(3).boundingBox();
  await snap(page, 'refused', { clip: { x: 0, y: 48, width: 1060, height: row.y + row.height - 48 } });
  await w.stop();
}
if (wanted('gone')) {
  const w = await world('january', { play: gone });
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await narrow(page, 1060);
  await button(page, 'อ่านใหม่ทั้งบริษัท');
  await see(page, 'ทะเบียนหายพร้อมกันหลายใบ');
  await button(page, 'ทะเบียนถูกลบจริง');
  await see(page, 'ลบจริง อ่านต่อ');
  await page.waitForTimeout(500);                     // the dialog opens slowly
  const box = await page.getByRole('dialog').boundingBox();
  await snap(page, 'gone', { clip: box });
  await w.stop();
}
if (wanted('single')) {
  const w = await world('january'), keeper = await w.as('weld.keeper');
  await w.sim('change', { asset: '200012-0', fields: { room: 'W-02' } });
  for (const _ of [1, 2]) await keeper.post('/items/M-000012/refresh');
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await narrow(page, 1060);
  await see(page, 'รอบอ่าน');
  await page.locator('ui5-checkbox').click();
  await see(page, 'ทะเบียน 320015-0');
  await snap(page, 'single', { clip: await page.locator('section.card').last().boundingBox() });
  await w.stop();
}
