// Purchase orders of January to March 2028. See tools/CANON.md.
// keyOrder and otherOrder hold the same rows. Only the order differs in which the database hands them over: by key, as
// the old database happened to do, and shuffled. The second order is made up, it is not the order HANA would choose.
// order: number, PO date, vendor, material, quantity, unit, price
const ORDERS = [
  ['4500017103', '20280118', '100001', 'RM-STEEL-001', 2000, 'KG', 46],
  ['4500017106', '20280120', '100061', 'TG-LOCK-001', 200, 'PC', 122],
  ['4500017109', '20280127', '100063', 'PK-CARTON-001', 500, 'PC', 30],
  ['4500017114', '20280208', '100001', 'RM-STEEL-001', 1500, 'KG', 47.5],
  ['4500017118', '20280215', '100061', 'TG-LOCK-001', 300, 'PC', 124],
  ['4500017122', '20280308', '100001', 'RM-STEEL-001', 3000, 'KG', 49],
  ['4500017125', '20280313', '100063', 'PK-CARTON-001', 600, 'PC', 31.5],
  ['4500017131', '20280320', '100061', 'TG-LOCK-001', 150, 'PC', 125],
  ['4500017132', '20280320', '100062', 'TG-LOCK-001', 100, 'PC', 128],
  ['4500017135', '20280324', '100023', 'SP-BEARING-001', 10, 'PC', 875],
  ['4500017138', '20280302', '100023', 'SP-BEARING-001', 4, 'PC', 860],   // bought by phone on 2 March, keyed on 28 March
];
const VENDORS = [
  ['100001', 'Siam Steel Supply'], ['100023', 'Siam Bearing Parts'], ['100061', 'Bangna Lock Trading'],
  ['100062', 'Chonburi Hardware Center'], ['100063', 'Rayong Carton Pack'],
];

const rows = (orders, vendors) => ({
  EKKO: orders.map(([ebeln, bedat, lifnr]) => ({ ebeln, bedat, aedat: ebeln === '4500017138' ? '20280328' : bedat, lifnr: lifnr.padStart(10, '0'), bukrs: '1000', bstyp: 'F', bsart: 'NB', ekorg: '1000', ekgrp: '101', waers: 'THB' })),
  EKPO: orders.map(([ebeln, , , matnr, menge, unit, netpr]) => ({ ebeln, ebelp: '00010', matnr, werks: '1000', menge, meins: unit, bprme: unit, netpr, peinh: 1, netwr: menge * netpr })),
  LFA1: vendors.map(([lifnr, name1]) => ({ lifnr: lifnr.padStart(10, '0'), land1: 'TH', name1 })),
});
const pick = (list, numbers) => numbers.map((n) => list.find(([key]) => key.endsWith(n)));

export const keyOrder = rows(ORDERS, VENDORS);
export const otherOrder = rows(
  pick(ORDERS, ['109', '122', '118', '138', '132', '114', '106', '131', '125', '103', '135']),
  pick(VENDORS, ['001', '063', '023', '061', '062']),
);
