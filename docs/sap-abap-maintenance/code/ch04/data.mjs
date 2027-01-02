// Credit memos and the invoices they refer to, December 2027 and January 2028. See tools/CANON.md.
const line = { bukrs: '1000', buzei: '001', waers: 'THB' };
const invoice = (row) => ({ ...line, blart: 'DR', shkzg: 'S', wrbtr: row.dmbtr, ...row });
const memo = (row) => ({ ...line, blart: 'DG', shkzg: 'H', wrbtr: row.dmbtr, rebzz: '001', ...row });
const cleared = { augbl: '1400000612', augdt: '20271228' };
const log = (belnr, gjahr, erdat, erzet) => ({ bukrs: '1000', belnr, gjahr, erdat, erzet, ernam: 'FIUSER01' });

export const data = {
  BSID: [
    invoice({ kunnr: '0000200015', belnr: '1800000003', gjahr: '2027', budat: '20270114', xblnr: 'TC-7001-0006', dmbtr: 12840 }),
    invoice({ kunnr: '0000200011', belnr: '1800000058', gjahr: '2027', budat: '20271224', xblnr: 'TC-7012-0027', dmbtr: 10700 }),
    invoice({ kunnr: '0000200011', belnr: '1800000003', gjahr: '2028', budat: '20280106', xblnr: 'TC-7101-0004', dmbtr: 7704 }),
    memo({ kunnr: '0000200011', belnr: '1600000004', gjahr: '2028', budat: '20280111', xblnr: 'CN-7101-0001', dmbtr: 856, rebzg: '1800000058', rebzj: '2027' }),
    memo({ kunnr: '0000200011', belnr: '1600000005', gjahr: '2028', budat: '20280112', xblnr: 'CN-7101-0002', dmbtr: 428, rebzg: '1800000003', rebzj: '2028' }),
    memo({ kunnr: '0000200015', belnr: '1600000006', gjahr: '2028', budat: '20280113', xblnr: 'CN-7101-0003', dmbtr: 1712, rebzg: '1800000003', rebzj: '2027' }),
  ],
  BSAD: [
    invoice({ ...cleared, kunnr: '0000200011', belnr: '1800000055', gjahr: '2027', budat: '20271210', xblnr: 'TC-7012-0009', dmbtr: 8560 }),
    memo({ ...cleared, kunnr: '0000200011', belnr: '1600000038', gjahr: '2027', budat: '20271221', xblnr: 'CN-7012-0003', dmbtr: 342.4, rebzg: '1800000055', rebzj: '2027' }),
  ],
  ZFIT_CM_LOG: [
    log('1600000005', '2027', '20270129', '153000'), log('1600000038', '2027', '20271221', '101500'),
    log('1600000004', '2028', '20280111', '143000'), log('1600000006', '2028', '20280113', '094500'),
  ],
};
