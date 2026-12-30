// Pictures of chapter 11: the screens after the first draft, the states of a page, Thai lines and colours.
import { see, snap, world } from '../e2e/world.mjs';

const button = (page, name) => page.getByRole('button', { name, exact: true }).last().click();
const upper = { clip: { x: 0, y: 0, width: 390, height: 330 } };

// 12.02.2027: the head of the department has said yes, the welding machine is to be received
const w = await world('approved');
let p = await w.open('weld.keeper', '/');
await see(p, 'รับมอบของ');
await snap(p, 'home');
await button(p, 'ค้นหาของ');
await see(p, 'เครื่องเชื่อมจุด 35 kVA');
await snap(p, 'list-phone');
p = await w.open('weld.keeper', '/receipts');
await see(p, 'RQ-2027-0015');
await snap(p, 'receipts');
p = await w.open('acc.asset', '/items', { device: 'pc', height: 620 });
await see(p, 'เลขสินทรัพย์');
await snap(p, 'list-pc');

// waiting and error are made here: an answer that never comes, and one that says 500
p = await w.open('weld.keeper', '/');
await see(p, 'รับมอบของ');
await p.route('**/api/items*', () => { });
await button(p, 'ค้นหาของ');
await see(p, 'กำลังโหลด');
await snap(p, 'loading', upper);
p = await w.open('press.keeper', '/receipts');
await see(p, 'ไม่มีของรอรับ');
await snap(p, 'empty', upper);
p = await w.open('weld.keeper', '/');
await see(p, 'รับมอบของ');
await p.route('**/api/items*', r => r.fulfill({ status: 500, body: '{}' }));
await button(p, 'ค้นหาของ');
await see(p, 'ลองใหม่');
await snap(p, 'error', upper);
await w.stop();

// the same words with the line heights of UI5 and with ours
const c = await world('counting');
p = await c.open('count.a', '/count');
await see(p, 'รายการในโทรศัพท์');
const words = async name => {
  const from = await p.getByText('รายการในโทรศัพท์').first().boundingBox();
  const to = await p.locator('.count-round ui5-message-strip').boundingBox();
  await snap(p, name, { clip: { x: 20, y: from.y - 4, width: 350, height: to.y + to.height + 12 - from.y } });
};
await words('thai');
await p.evaluate(() => {
  for (const { cssRules } of document.styleSheets) for (const r of cssRules)
    if (/ui5-|strip-lines/.test(r.selectorText)) r.style.removeProperty('line-height');
});
await words('thai-ui5');
await c.stop();

// a column of status, and what somebody with a red-green deficiency sees of it
const o = await world('closed-sent');
p = await o.open('ams.admin', '/sap/outbox', { device: 'pc', height: 760 });
await see(p, 'SAP ไม่รับ');
const day = await p.getByText('วันที่มีผล', { exact: true }).boundingBox();
const rows = { clip: { x: day.x - 12, y: day.y - 8, width: 270, height: 200 } };
await snap(p, 'colour', rows);
const chrome = await p.context().newCDPSession(p);
await chrome.send('Emulation.setEmulatedVisionDeficiency', { type: 'deuteranopia' });
await snap(p, 'colour-blind', rows);
await o.stop();
