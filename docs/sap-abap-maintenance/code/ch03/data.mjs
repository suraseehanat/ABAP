// Purchase orders 4500017001 to 4500017015 on the morning of 13 January 2028. See tools/CANON.md.
const pad = (n, length) => String(n).padStart(length, '0');
const EKKO = [], EKPO = [], EKET = [], EKBE = [];
let material = 5000006901;

// order(number, vendor, date, purchasing group, [[text, unit, price, ordered, delivery date, receipts, more], ...])
// receipts: [posting date, quantity], a negative quantity is a reversal
function order(number, vendor, bedat, ekgrp, items) {
  const ebeln = String(number);
  EKKO.push({ ebeln, bstyp: 'F', bsart: 'NB', aedat: bedat, ernam: 'MMUSER01', lifnr: pad(vendor, 10), ekorg: '1000', ekgrp, waers: 'THB', bedat });
  items.forEach(([txz01, meins, netpr, menge, eindt, receipts = [], more = {}], i) => {
    const key = { ebeln, ebelp: pad((i + 1) * 10, 5) };
    EKPO.push({ ...key, aedat: bedat, txz01, werks: '1000', menge, meins, netpr, peinh: 1, netwr: netpr * menge, ...more });
    EKET.push({ ...key, etenr: '0001', eindt, menge, wemng: receipts.reduce((sum, [, quantity]) => sum + quantity, 0) });
    for (const [budat, quantity] of receipts) {
      EKBE.push({ ...key, zekkn: '00', vgabe: '1', gjahr: budat.slice(0, 4), belnr: String(material++), buzei: '0001', bewtp: 'E', budat,
        bwart: quantity < 0 ? '102' : '101', menge: Math.abs(quantity), shkzg: quantity < 0 ? 'H' : 'S' });
    }
  });
}

const steel = { matnr: 'RM-STEEL-001' }, bearing = { matnr: 'SP-BEARING-001' };
order(4500017001, 100043, '20271213', '101', [['Welding wire 0.8 mm', 'KG', 95, 300, '20280107', [['20280105', 200]]]]);
order(4500017002, 100043, '20271213', '101', [['Welding gloves', 'PC', 120, 50, '20280106', [['20280105', 48]], { elikz: 'X' }]]);
order(4500017003, 100001, '20271214', '101', [['Steel sheet 1.2 mm', 'KG', 45, 2000, '20280110', [['20280107', 1200]], steel]]);
order(4500017004, 100021, '20271215', '102', [
  ['Toner cartridge black', 'PC', 2400, 12, '20280112', [['20280106', 4]]],
  ['Whiteboard 120 x 90 cm', 'PC', 1900, 3, '20280118'],
]);
order(4500017006, 100023, '20271216', '101', [['Bearing 6204', 'PC', 850, 40, '20280114', [['20280110', 25], ['20280110', -5]], bearing]]);
order(4500017007, 100001, '20271217', '101', [['Steel sheet 1.2 mm', 'KG', 45, 1000, '20280111', [['20280111', 1000]], steel]]);
order(4500017008, 100011, '20271220', '101', [['Air hose 10 m', 'PC', 650, 10, '20280112', [['20280111', 10]]]]);
order(4500017009, 100021, '20271221', '102', [['Office chair', 'PC', 1850, 10, '20280113', [['20280112', 10]]]]);
order(4500017012, 100001, '20271227', '102', [
  ['Steel sheet 1.2 mm', 'KG', 45, 3000, '20280120', [], steel],
  ['Steel sheet 1.2 mm', 'KG', 45, 500, '20280120', [], { ...steel, loekz: 'L' }],
]);
order(4500017015, 100023, '20280105', '101', [['Bearing 6204', 'PC', 850, 10, '20280121', [], bearing]]);

const LFA1 = [[100001, 'Siam Steel Supply'], [100011, 'Thai Air Tools'], [100021, 'Eastern Office Supply'], [100023, 'Siam Bearing Parts'],
  [100043, 'Rayong Welding Supply']].map(([lifnr, name1]) => ({ lifnr: pad(lifnr, 10), land1: 'TH', name1 }));

export const data = { EKKO, EKPO, EKET, EKBE, LFA1 };
export const wednesday = { ...data, EKBE: EKBE.filter((receipt) => receipt.budat < '20280112') };
