// The January orders, and orders of September to December 2027 that are fully delivered: what piles up in VBAK while
// the list stays the same. Every third old order has two items. Chapter 9 can import january and withFlow from here.
import { january as open, orders } from '../orders.mjs';

const CUSTOMERS = [200001, 200002, 200003];
const date = (days) => new Date(Date.UTC(2027, 8, 1 + days)).toISOString().slice(0, 10).replaceAll('-', '');

const delivered = (count) => Array.from({ length: count }, (_, i) => {
  const cabinets = 5 + (i * 7) % 36;
  const items = [['FG-CABINET-001', cabinets, cabinets]];
  if (i % 3 === 2) items.push(['TG-LOCK-001', 10 + (i * 11) % 41, 10 + (i * 11) % 41]);
  const day = Math.floor((i * 120) / 600);
  return [14001 + i, CUSTOMERS[i % 3], date(day + 10), items, { erdat: date(day) }];
});

// The document flow of the deliveries: VBFA gets a row for every delivery item that refers to an order item
export const withFlow = (data) => ({ ...data, VBFA: data.LIPS.map((d) => ({
  vbelv: d.vgbel, posnv: d.vgpos, vbeln: d.vbeln, posnn: d.posnr, vbtyp_n: 'J', vbtyp_v: 'C', rfmng: d.lfimg, meins: d.vrkme, erdat: d.erdat, matnr: d.matnr,
})) });
const together = (...parts) => Object.fromEntries(Object.keys(parts[0]).map((table) => [table, parts.flatMap((p) => p[table])]));

const old = (count) => orders(delivered(count), 80027001);
export const january = withFlow(open);
export const old300 = withFlow(together(old(300), open));
export const data = withFlow(together(old(600), open));

// One order that was delivered twice with the same quantity: 40 ordered, 10 and 10 delivered
const order14999 = orders([[14999, 200003, '20280131', [['FG-CABINET-001', 40, 10]]]], 80027998);
export const twice = withFlow({ ...order14999, LIPS: [...order14999.LIPS, { ...order14999.LIPS[0], vbeln: '0080027999' }] });
