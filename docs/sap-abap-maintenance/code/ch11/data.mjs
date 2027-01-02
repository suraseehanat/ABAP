// Users, materials and message texts of chapter 11, and the orders of the morning of 21 February 2028.
import { orders } from '../orders.mjs';

const USR01 = [
  { bname: 'SDUSER01', datfm: '1', dcpfm: 'X' },     // DD.MM.YYYY  1,234,567.89   keys the file every week
  { bname: 'SDUSER02', datfm: '2', dcpfm: 'X' },     // MM/DD/YYYY  1,234,567.89   stood in on 21 February
  { bname: 'DEVUSER01', datfm: '1', dcpfm: '' },     // DD.MM.YYYY  1.234.567,89   you
  { bname: 'BATCHUSER', datfm: '1', dcpfm: '' },
];
const MVKE = ['FG-CABINET-001', 'TG-LOCK-001'].map((matnr) => ({ matnr, vkorg: '1000', vtweg: '10' }));
const T100 = [
  ['00', '065', 'Enter date in the format &1'],
  ['V1', '311', '&1 &2 has been saved'],
  ['V1', '382', 'Material &1 is not defined for sales org.&2, distr.chan.&3, language &4'],
].map(([arbgb, msgnr, text]) => ({ sprsl: 'E', arbgb, msgnr, text }));

// What VA01 made of the file for SDUSER02: two dates wrong, and nothing for PO-2028-0044 and PO-2028-0045
const made = { erdat: '20280221' };
const morning = orders([
  [15101, 200001, '20280203', [['FG-CABINET-001', 12]], { ...made, bstnk: 'PO-2028-0041' }],
  [15102, 200001, '20280303', [['FG-CABINET-001', 8], ['TG-LOCK-001', 24]], { ...made, bstnk: 'PO-2028-0042' }],
  [15103, 200001, '20280603', [['FG-CABINET-001', 10]], { ...made, bstnk: 'PO-2028-0043' }],
]);
morning.VBAK.forEach((order) => { order.ernam = 'SDUSER02'; });

export const data = { USR01, MVKE, T100, ...morning };     // S4P after the upload
export const empty = { USR01, MVKE, T100 };                // S4Q before the BAPI runs
