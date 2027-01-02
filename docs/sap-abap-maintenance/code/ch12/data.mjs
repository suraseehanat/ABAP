// S4P on the night of 28 February 2028: materials and messages of chapter 11, no orders from files yet.
import { empty } from '../ch11/data.mjs';

const order = (number, po, vdatu, erzet) => ({ vbeln: String(number).padStart(10, '0'), bstnk: po, kunnr: '0000200001', vbtyp: 'C', auart: 'TA',
  vkorg: '1000', vtweg: '10', spart: '00', vdatu, erdat: '20280229', erzet, ernam: 'BATCHUSER' });

export const data = { ...empty };

// S4P on 1 March: what the two runs of the old program left, after the sales office has deleted the second copies
export const march = { ...empty,
  MVKE: [...empty.MVKE, { matnr: 'FG-CABINET-004', vkorg: '1000', vtweg: '10' }],
  VBAK: [
    order(15121, 'PO-2028-0046', '20280306', '013000'), order(15122, 'PO-2028-0047', '20280307', '013000'), order(15123, 'PO-2028-0048', '20280307', '013000'),
    order(15127, 'PO-2028-0045', '20280308', '073200'), order(15128, 'PO-2028-0049', '20280309', '073200'), order(15129, 'PO-2028-0050', '20280310', '073200'),
  ] };
