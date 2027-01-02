const noTests = ['zcl_im_fi_invoice_check.clas.testclasses.abap'];

export const variants = {
  '1-before': { overlay: ['steps/1-before'], leaveOut: noTests },
  '2-moved': { overlay: ['steps/2-moved'] },
  '3-fixed': {},
};

export const cases = {
  freight: { text: 'the exit U901 of the validation, before and after the fix', variants: ['1-before', '3-fixed'], tests: 'ltc_u901' },
  memo: { text: 'the check of the BAdI INVOICE_UPDATE, before and after the fix', variants: ['2-moved', '3-fixed'], tests: 'ltc_memo_missing' },
  save: { text: 'the same check called as the BAdI, in all three versions', variants: ['1-before', '2-moved', '3-fixed'], program: 'zsim_save', data: 'save' },
  list: { text: 'every place where the company runs inside SAP', variants: ['3-fixed'], program: 'zbcr_exit_list' },
};
