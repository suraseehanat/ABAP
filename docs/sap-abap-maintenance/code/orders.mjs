// The open sales orders of January 2028, for every chapter that works with ZSDR_OPEN_ORDER. See tools/CANON.md.
// order(number, customer, requested date, [[material, ordered, delivered], ...])
const NAMES = { 'FG-CABINET-001': ['Steel cabinet 2 doors', 1500], 'TG-LOCK-001': ['Cabinet lock set', 180] };
const pad = (n, length) => String(n).padStart(length, '0');

export function orders(list, firstDelivery = 80028001) {
  const out = { VBAK: [], VBAP: [], VBUP: [], VBEP: [], LIPS: [] };
  let delivery = firstDelivery;
  for (const [number, customer, vdatu, items, more = {}] of list) {
    const vbeln = pad(number, 10);
    let total = 0;
    for (const [i, [matnr, ordered, delivered = 0]] of items.entries()) {
      const [arktx, price] = NAMES[matnr];
      const item = { vbeln, posnr: pad((i + 1) * 10, 6) };
      total += ordered * price;
      out.VBAP.push({ ...item, matnr, arktx, pstyv: 'TAN', kwmeng: ordered, vrkme: 'PC', netpr: price, netwr: ordered * price, waerk: 'THB', werks: '1000', lgort: 'FG01' });
      out.VBUP.push({ ...item, lfsta: delivered === 0 ? 'A' : delivered < ordered ? 'B' : 'C', gbsta: delivered === 0 ? 'A' : delivered < ordered ? 'B' : 'C' });
      out.VBEP.push({ ...item, etenr: '0001', edatu: vdatu, wmeng: ordered, bmeng: ordered, vrkme: 'PC' });
      if (delivered) out.LIPS.push({ vbeln: pad(delivery, 10), posnr: pad((i + 1) * 10, 6), erdat: more.delivered ?? vdatu, matnr, werks: '1000', lgort: 'FG01', lfimg: delivered, vrkme: 'PC', vgbel: vbeln, vgpos: item.posnr });
    }
    if (items.some(([, , d]) => d)) delivery += 1;
    out.VBAK.push({ vbeln, erdat: more.erdat ?? '20271220', audat: more.erdat ?? '20271220', ernam: 'SDUSER01', vbtyp: 'C', auart: 'OR', vkorg: '1000', vtweg: '10', spart: '00', kunnr: pad(customer, 10), vdatu, netwr: total, waerk: 'THB', bstnk: more.bstnk ?? '' });
  }
  return out;
}

export const january = orders([
  [15001, 200001, '20280105', [['FG-CABINET-001', 20, 20]]],
  [15002, 200002, '20280107', [['FG-CABINET-001', 30, 18], ['TG-LOCK-001', 30, 30]]],
  [15003, 200003, '20280107', [['FG-CABINET-001', 10]]],
  [15004, 200001, '20280112', [['FG-CABINET-001', 25]]],
  [15005, 200002, '20280114', [['FG-CABINET-001', 15], ['TG-LOCK-001', 50]]],
  [15006, 200003, '20280118', [['FG-CABINET-001', 40, 10]]],
  [15007, 200001, '20280121', [['FG-CABINET-001', 12]]],
  [15008, 200002, '20280128', [['FG-CABINET-001', 60]]],
]);
