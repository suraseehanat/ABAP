// The credit memos of chapter 4 with their texts, and five of February 2028. See tools/CANON.md.
// The tax numbers are made up.
const line = { bukrs: '1000', buzei: '001', waers: 'THB' };
const invoice = (row) => ({ ...line, blart: 'DR', shkzg: 'S', wrbtr: row.dmbtr, ...row });
const memo = (row) => ({ ...line, blart: 'DG', shkzg: 'H', wrbtr: row.dmbtr, rebzz: '001', ...row });
const cleared = { augbl: '1400000612', augdt: '20271228' };
const vat = (net) => Math.round(net * 107) / 100;
const log = (belnr, gjahr, erdat, erzet) => ({ bukrs: '1000', belnr, gjahr, erdat, erzet, ernam: 'FIUSER01' });

const EASTERN = '0000200011';
const RAYONG = '0000200015';

export const data = {
  $alone: true,
  KNA1: [
    { kunnr: EASTERN, land1: 'TH', name1: 'Eastern Scrap Trading', stcd3: '0999999999991' },
    { kunnr: RAYONG, land1: 'TH', name1: 'Rayong Metal Recycling', stcd3: '0999999999982' },
  ],
  BSID: [
    invoice({ kunnr: RAYONG, belnr: '1800000003', gjahr: '2027', budat: '20270114', xblnr: 'TC-7001-0006', dmbtr: 12840 }),
    invoice({ kunnr: EASTERN, belnr: '1800000058', gjahr: '2027', budat: '20271224', xblnr: 'TC-7012-0027', dmbtr: 10700 }),
    invoice({ kunnr: EASTERN, belnr: '1800000003', gjahr: '2028', budat: '20280106', xblnr: 'TC-7101-0004', dmbtr: 7704 }),
    memo({ kunnr: EASTERN, belnr: '1600000004', gjahr: '2028', budat: '20280111', xblnr: 'CN-7101-0001', dmbtr: 856, rebzg: '1800000058', rebzj: '2027', sgtxt: 'Steel scrap, weight short 100 KG' }),
    memo({ kunnr: EASTERN, belnr: '1600000005', gjahr: '2028', budat: '20280112', xblnr: 'CN-7101-0002', dmbtr: 428, rebzg: '1800000003', rebzj: '2028', sgtxt: 'Steel scrap, weight short 50 KG' }),
    memo({ kunnr: RAYONG, belnr: '1600000006', gjahr: '2028', budat: '20280113', xblnr: 'CN-7101-0003', dmbtr: 1712, rebzg: '1800000003', rebzj: '2027', sgtxt: 'Steel scrap, weight short 200 KG' }),
    memo({ kunnr: RAYONG, belnr: '1600000007', gjahr: '2028', budat: '20280203', xblnr: 'CN-7102-0001', dmbtr: vat(30 * 8), rebzg: '1800000003', rebzj: '2027', sgtxt: 'Steel scrap, weight short 30 KG' }),
    memo({ kunnr: EASTERN, belnr: '1600000008', gjahr: '2028', budat: '20280208', xblnr: 'CN-7102-0002', dmbtr: vat(1250 * 0.5), rebzg: '1800000058', rebzj: '2027', sgtxt: 'Steel scrap, price cut 0.50 THB/KG, moisture 4 %' }),
    memo({ kunnr: EASTERN, belnr: '1600000009', gjahr: '2028', budat: '20280208', xblnr: 'CN-7102-0003', dmbtr: vat(20 * 8), rebzg: '1800000003', rebzj: '2028', sgtxt: 'Steel scrap, weight short 20 KG' }),
    memo({ kunnr: RAYONG, belnr: '1600000010', gjahr: '2028', budat: '20280210', xblnr: 'CN-7102-0004', dmbtr: vat(45 * 8), rebzg: '1800000003', rebzj: '2027', sgtxt: 'Steel scrap, oil contamination 45 KG returned' }),
    memo({ kunnr: RAYONG, belnr: '1600000011', gjahr: '2028', budat: '20280211', xblnr: 'CN-7102-0005', dmbtr: vat(1500 * 0.4), rebzg: '1800000003', rebzj: '2027', sgtxt: 'Steel scrap, price cut 0.40 THB/KG, wrong grade' }),
  ],
  BSAD: [
    invoice({ ...cleared, kunnr: EASTERN, belnr: '1800000055', gjahr: '2027', budat: '20271210', xblnr: 'TC-7012-0009', dmbtr: 8560 }),
    memo({ ...cleared, kunnr: EASTERN, belnr: '1600000038', gjahr: '2027', budat: '20271221', xblnr: 'CN-7012-0003', dmbtr: 342.4, rebzg: '1800000055', rebzj: '2027', sgtxt: 'Steel scrap, weight short 40 KG' }),
  ],
  ZFIT_CM_LOG: [
    log('1600000038', '2027', '20271221', '101500'), log('1600000004', '2028', '20280111', '143000'), log('1600000006', '2028', '20280113', '094500'),
  ],
};
