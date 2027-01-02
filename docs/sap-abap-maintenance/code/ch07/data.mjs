// Receivables of company code 1000 around the key date 31.01.2028. See tools/CANON.md.
// Scrap metal documents are those of chapter 4, with the terms of payment that chapter 4 does not need.
import { data as scrap } from '../ch04/data.mjs';

const days = { N030: 30, N014: 14 };
const line = { bukrs: '1000', waers: 'THB' };
const terms = (zfbdt, zterm) => ({ zfbdt, zterm, zbd1t: days[zterm] });
const gross = (cabinets, locks = 0) => Number(((cabinets * 1500 + locks * 180) * 1.07).toFixed(2));

// An item that names an invoice takes the baseline date and the terms of that invoice
const withTerms = (rows) => rows.map((row) => {
  const invoice = row.rebzg ? rows.find((r) => r.belnr === row.rebzg && r.gjahr === row.rebzj) : row;
  return { ...row, ...terms(invoice.budat, 'N014') };
});
const scrapOpen = withTerms(scrap.BSID);
const scrapCleared = withTerms(scrap.BSAD);

const billing = (kunnr, belnr, budat, amount, more = {}) => ({
  ...line, kunnr, belnr, gjahr: budat.slice(0, 4), buzei: '001', blart: 'RV', shkzg: 'S', bschl: '01', budat, bldat: budat,
  xblnr: belnr, dmbtr: amount, wrbtr: amount, ...terms(budat, 'N030'), ...more,
});
const payment = (kunnr, belnr, budat, amount, more = {}) => ({
  ...line, kunnr, belnr, gjahr: budat.slice(0, 4), buzei: '002', blart: 'DZ', shkzg: 'H', bschl: '15', budat, bldat: budat,
  dmbtr: amount, wrbtr: amount, ...terms(budat, ''), zbd1t: 0, ...more,
});

// Bangkok Office Mart paid these two on the morning of 01.02.2028
const paidToday = [
  billing('0000200001', '0090041006', '20271220', gross(35)),
  billing('0000200001', '0090041009', '20271228', gross(26)),
];
const today = { augdt: '20280201', augbl: '1400000004' };

const open = [
  billing('0000200003', '0090041001', '20271102', gross(25)),
  billing('0000200002', '0090041004', '20271202', gross(15)),
  billing('0000200001', '0090041012', '20280105', gross(20)),
  billing('0000200002', '0090041014', '20280107', gross(18, 30)),
  billing('0000200003', '0090041019', '20280119', gross(10)),
  // part payment of 90041001, which stays open
  payment('0000200003', '1400000003', '20280120', 20000, { ...terms('20271102', 'N030'), rebzg: '0090041001', rebzj: '2027', rebzz: '001' }),
  ...scrapOpen,
];

const clerk = (kunnr, busab, zterm, bukrs = '1000', erdat = '20260105') =>
  ({ kunnr, bukrs, erdat, ernam: 'FIUSER01', busab, akont: '0001120100', zterm });
const KNB1 = [
  clerk('0000200001', '11', 'N030'),
  clerk('0000200002', '11', 'N030'),
  clerk('0000200002', '21', 'N030', '2000', '20280124'),   // opened in the service company
  clerk('0000200003', '11', 'N030'),
  clerk('0000200011', '12', 'N014'),
  clerk('0000200015', '12', 'N014'),
];

export const data = {
  KNB1,
  BSID: open,
  BSAD: [...paidToday.map((row) => ({ ...row, ...today })), payment('0000200001', '1400000004', '20280201', gross(35) + gross(26), today), ...scrapCleared],
};
// The same company on the evening of 31.01.2028, before the payment of 01.02
export const evening = { KNB1, BSID: [...open, ...paidToday], BSAD: scrapCleared };
