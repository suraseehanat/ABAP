// Pictures of chapter 02: AMS on the morning it goes live, before and after the first question to SAP.
import { see, snap, world } from '../e2e/world.mjs';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
/** The screen grows to the whole page, then a part of it is taken: from one element down to the end of another. */
async function part(page, name, from, to, margin = 10) {
  const { width } = page.viewportSize();
  await page.setViewportSize({ width, height: await page.evaluate(() => document.body.scrollHeight) });
  await page.waitForTimeout(300);
  const a = await from.boundingBox(), b = await to.boundingBox(), y = Math.max(0, a.y - margin);
  await snap(page, name, { clip: { x: 0, y, width, height: b.y + b.height + margin - y } });
}
const sapCard = page => page.locator('.card', { hasText: 'สำเนาจาก SAP' }).last();
const refresh = page => page.getByRole('button', { name: 'อ่านใหม่', exact: true }).last();

const w = await world('golive');
if (wanted('before') || wanted('after')) {
  const p = await w.open('weld.keeper', '/items/M-000012');
  await see(p, 'ยังไม่เคยอ่านเลขนี้จาก SAP');
  await part(p, 'before', sapCard(p), refresh(p), 14);
  await button(p, 'อ่านใหม่');
  await see(p, 'อ่านจาก SAP เมื่อ');
  await part(p, 'after', sapCard(p), refresh(p), 14);
}
if (wanted('building')) {
  const p = await w.open('acc.asset', '/items/M-000001');
  await see(p, 'ยังไม่เคยอ่านเลขนี้จาก SAP');
  await button(p, 'อ่านใหม่');
  await see(p, 'อ่านจาก SAP เมื่อ');
  await part(p, 'building', sapCard(p), sapCard(p), 12);
}
await w.stop();
