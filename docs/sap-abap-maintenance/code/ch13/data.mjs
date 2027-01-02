// What the sample company has hung into SAP, March 2028
const invoice = (row) => ({ gjahr: '2028', bukrs: '1000', waers: 'THB', xrech: 'X', ...row });

// Four invoices for the BAdI of the invoice verification
export const save = {
  RBKP: [
    invoice({ belnr: '1', lifnr: '0000100001', rmwwr: 25680 }),
    invoice({ belnr: '2', lifnr: '0000100001', rmwwr: 114356.25 }),
    invoice({ belnr: '3', lifnr: '0000100023', rmwwr: 114356.25 }),
    invoice({ belnr: '4', lifnr: '0000100023', rmwwr: 114356.25, bktxt: 'MEMO-7103-002' }),
  ],
};

export const data = {
  T001D: [
    { bukrs: '1000', event: '0001', valid: 'ZFIHEAD', activ: '0' },
    { bukrs: '1000', event: '0002', valid: 'ZFI1000', activ: '1' },
  ],
  T001Q: [{ bukrs: '1000', event: '0002', subst: 'ZFITEXT', activ: '1' }],
  SXC_ATTR: [{ imp_name: 'ZPP_JIG_CHECK', active: 'X' }],
  SXC_EXIT: [{ imp_name: 'ZPP_JIG_CHECK', exit_name: 'WORKORDER_CONFIRM' }],
  BADIIMPL_ENH: [
    { enhname: 'ZFI_INVOICE_CHECK', badi_impl: 'ZFI_INVOICE_CHECK', badi_name: 'INVOICE_UPDATE', active: 'X' },
    { enhname: 'ZFI_INVOICE_OLD', badi_impl: 'ZFI_INVOICE_OLD', badi_name: 'INVOICE_UPDATE', active: '' },
  ],
  MODATTR: [{ name: 'ZAA01', status: 'A' }],
  MODACT: [{ name: 'ZAA01', typ: '', member: '' }, { name: 'ZAA01', typ: '', member: 'AIST0002' }],
  TBE24: [{ prdkt: 'ZFI', aktiv: 'X' }],
  TBE34: [{ event: '00001030', prdkt: 'ZFI', funct: 'ZFI_BTE_00001030' }],
};
