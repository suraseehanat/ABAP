// Pictures of chapter 20: the first morning with SAP, and what AMS does not know after a restore.
import { see, snap, world } from '../e2e/world.mjs';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const part = (y, height, width = 390) => ({ clip: { x: 0, y, width, height } });

if (wanted('morning')) {                              // Tuesday 12.01.2027, one minute after the first reading
  const w = await world('firstread');
  const page = await w.open('ams.admin', '/sap/sync', { device: 'pc' });
  await page.setViewportSize({ width: 960, height: 900 });
  await see(page, 'ทะเบียนทั้งบริษัท');
  const end = await page.locator('ui5-table-row').last().boundingBox();
  await snap(page, 'morning', part(58, Math.round(end.y + end.height + 10 - 58), 960));
  await w.stop();
}

if (wanted('restored')) {
  // AMS stands where it was on 12 February. SAP has got the move of 15 February in the meantime
  const w = await world('approved', { play: async p => {
    await p.sim('day', { date: '2027-02-15' });
    await p.sim('change', { asset: '200012-0', from: '2027-02-15', fields: { room: 'W-02' } });
    p.at('2027-02-15 17:00');
  } });
  await (await w.as('ams.admin')).post('/sync');
  const page = await w.open('weld.keeper', '/');
  for (let i = 0; i < 20 && !await page.getByText('ตรวจข้อมูลที่ไม่ตรงกับ SAP').count(); i++) {
    await page.waitForTimeout(500);
    await page.reload();
  }
  await see(page, 'ตรวจข้อมูลที่ไม่ตรงกับ SAP');
  await snap(page, 'restored-home', part(0, 326));
  await page.goto(`${w.url}/conflicts`);
  await page.getByText('ที่ตั้งของเครื่องเชื่อมจุด 35 kVA').click();
  await see(page, 'มีคนแก้ใน SAP เดิมเป็น W-01');
  await snap(page, 'restored-place', part(48, 300));
  await w.stop();
}
process.exit(0);
