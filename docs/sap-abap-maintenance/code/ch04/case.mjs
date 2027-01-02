const noTests = { 'zfir_credit_memo_t99.prog.abap': () => '* no tests yet\n' };
// What the debugger shows at READ TABLE, written out
const trace = {
  'zfir_credit_memo_f01.prog.abap': (source) => source.replace('    IF sy-subrc = 0.\n      gs_output-inv_xblnr', `\
    WRITE / |memo { gs_memo-belnr }/{ gs_memo-gjahr } refers to { gs_memo-rebzg }/{ gs_memo-rebzj }: sy-subrc { sy-subrc }|.
$&`).replace('  LOOP AT gt_memo INTO gs_memo.', `\
  LOOP AT gt_invoice INTO gs_invoice.
    WRITE / |GT_INVOICE[{ sy-tabix }] { gs_invoice-kunnr } { gs_invoice-belnr } { gs_invoice-gjahr } { gs_invoice-xblnr }|.
  ENDLOOP.
$&`),
};

export const variants = {
  '1-before': { overlay: ['steps/1-before'], change: noTests },
  '2-moved': { overlay: ['steps/2-moved'] },
  '3-fixed': {},
  trace: { overlay: ['steps/1-before'], change: { ...noTests, ...trace }, lint: false },
};

const memos = { program: 'zfir_credit_memo', inputs: { p_bukrs: '1000', s_budat: [['I', 'BT', '20271201', '20280114']] } };
export const cases = {
  list: { text: 'the list before and after the fix', variants: ['1-before', '3-fixed'], ...memos },
  trace: { text: 'what READ TABLE gets and returns before the fix', variants: ['trace'], ...memos },
  test: { text: 'the unit tests before and after the fix', variants: ['2-moved', '3-fixed'], tests: 'ltc_find_invoice' },
  cross: { text: 'credit memos that refer to an invoice of another year', variants: ['3-fixed'], program: 'zfir_cm_cross_year' },
};
