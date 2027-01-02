// The January orders with the schedule lines they really have. orders() gives every item one line that is confirmed in
// full on the requested date; the availability check said something else for three of them.
import { january } from '../ch08/data.mjs';

const line = (order, etenr, edatu, wmeng, bmeng) => ({ vbeln: `00000${order}`, posnr: '000010', etenr, edatu, wmeng, bmeng, vrkme: 'PC' });
const checked = [
  line(15003, '0001', '20280107', 10, 0),    // nothing confirmed
  line(15006, '0001', '20280118', 40, 10),   // in two parts, the first one is delivered
  line(15006, '0002', '20280221', 0, 30),
  line(15008, '0001', '20280128', 60, 0),    // two weeks later
  line(15008, '0002', '20280211', 0, 60),
];
const same = (a) => checked.some((b) => a.vbeln === b.vbeln && a.posnr === b.posnr);
export const data = { ...january, VBEP: [...january.VBEP.filter((l) => !same(l)), ...checked] };

// Test data only: order 15007 in yen. SAP keeps 18,000 yen in a field with two decimals, as 180.00.
const yen = (row) => (row.vbeln === '0000015007' ? { ...row, waerk: 'JPY', netwr: 180, ...(row.netpr ? { netpr: 15 } : {}) } : row);
export const withYen = { ...data, VBAK: data.VBAK.map(yen), VBAP: data.VBAP.map(yen) };
