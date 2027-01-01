// Pictures of chapter 05: what the administrator sees of the changes that AMS sends to SAP.
import { see, snap, world } from '../e2e/world.mjs';

/** The upper part of a message, on a page narrower than a screen, so that the words can be read in print. */
async function message(w, no, text, name, height) {
  const page = await w.open('ams.admin', `/sap/outbox/${no}`, { device: 'pc' });
  await page.setViewportSize({ width: 900, height: 900 });
  await see(page, text);
  await snap(page, name, { clip: { x: 0, y: 0, width: 900, height } });
}

/** Before the move arrives, accounting has opened an interval from March on. It took the old room with it. */
const newerInterval = async p => {
  await p.sim('change', { asset: '200012-0', from: '2027-03-01', fields: { room: 'W-01' } });
  await p.round(p.db, '2027-02-15 15:15');
};
const late = await world('moved', { play: newerInterval });
await message(late, 3, 'ZAMS 003', 'newer', 576);
await late.stop();

const sent = await world('sent');
await message(sent, 3, 'อ่านซ้ำแล้วค่าตรงกับที่ส่ง', 'message', 504);
await sent.stop();

const closed = await world('closed-sent');
await message(closed, 13, 'Last inventory on', 'count', 356);
await closed.stop();
