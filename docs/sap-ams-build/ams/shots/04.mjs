// Pictures of chapter 04: a period that does not fit the amounts of accounting, and June after it is published.
import { see, snap, world } from '../e2e/world.mjs';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
const type = async (page, id, text) => {
  const input = page.locator(`#${id}`).locator('input').first();
  await input.fill(text);
  await input.blur();
};
/** The page of a period, just wide enough for its table, so that the text can be read in print. */
async function values(w) {
  const page = await w.open('acc.asset', '/sap/values', { device: 'pc' });
  await page.setViewportSize({ width: 820, height: 1100 });
  return page;
}
const box = (page, selector) => page.locator(selector).last().boundingBox();
/** From the card with the status down to the end of the table. */
async function period(page, name) {
  const top = await page.locator('.sync-facts').boundingBox(), end = await box(page, '.sync-block');
  await snap(page, name, { clip: { x: 0, y: top.y - 12, width: 820, height: end.y + end.height - top.y + 24 } });
}

if (wanted('amounts') || wanted('differs')) {        // February, with the amounts of January
  const w = await world('conflict'), page = await values(w);
  await button(page, 'ยืนยันงวด 02/2027');
  for (const [assetClass, amount] of [['00001100', '150,000'], ['00002000', '137,000'], ['00003100', '40,000'],
    ['00003200', '4,000'], ['00005000', '2,500']]) await type(page, `class-${assetClass}`, amount);
  await see(page, '333,500.00');
  await page.waitForTimeout(500);                    // the dialog opens slowly
  const d = await page.getByRole('dialog').boundingBox();
  // otherwise the page behind shows at the round corners of the dialog
  const hide = await page.addStyleTag({ content: '.card { visibility: hidden }' });
  await snap(page, 'amounts', { clip: d });
  await hide.evaluate(style => style.remove());
  await button(page, 'ยืนยันและอ่านจาก SAP');
  await see(page, 'ยอดจาก SAP ไม่เท่ากับที่ยืนยัน');
  await period(page, 'differs');
  await w.stop();
}

if (wanted('june') || wanted('machine')) {           // the months until June, each one confirmed and published
  const w = await world('resolved', { play: async p => {
    const { 'acc.asset': by } = await p.people(p.db);
    for (const [moment, month, machines] of [['2027-03-03 14:30', 2, 141500], ['2027-04-05 14:30', 3, 146500],
      ['2027-05-04 14:30', 4, 146500], ['2027-06-03 14:30', 5, 146500], ['2027-07-05 14:30', 6, 171500]]) {
      if (month === 6) await p.morning(p.db, '2027-07-05');
      await p.closeMonth(p.db, by, moment, [2027, month], [150000, machines, 40000, 4000, 2500]);
    }
  } });
  const page = await values(w);
  await see(page, '368,000.00');
  await period(page, 'june');
  const phone = await w.open('weld.keeper', '/items/M-000012?tab=มูลค่า');
  await phone.setViewportSize({ width: 390, height: 1100 });        // the buttons at the foot are not in the picture
  await see(phone, '1,060,000.00');
  const plan = await box(phone, 'section.card, .card');
  await snap(phone, 'machine', { clip: { x: 0, y: 48, width: 390, height: plan.y + plan.height + 12 - 48 } });
  await w.stop();
}
process.exit(0);
