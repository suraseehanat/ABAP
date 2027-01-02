const F01 = 'zfif_credit_memo_f01.prog.abap';
const noTests = { 'zfif_credit_memo_t99.prog.abap': () => '* no tests yet\n' };
// The value of two fields after every statement that passes them on
const trace = (source) => source
  .replace('  ps_head-reason = gv_reason.\n', `\
$&  WRITE / |{ ps_memo-belnr } SGTXT { strlen( ps_memo-sgtxt ) } characters, GV_REASON { strlen( gv_reason ) }, | &&
          |GS_HEAD-REASON { strlen( ps_head-reason ) }|.
`)
  .replace('  IF ps_memo-kunnr <> gv_kunnr.\n', `\
  WRITE / |{ ps_memo-belnr } KUNNR { ps_memo-kunnr ALPHA = OUT } GV_KUNNR { gv_kunnr ALPHA = OUT }|.
$&`)
  .replace('  ps_head-kunnr = gs_kna1-kunnr.\n', `\
$&  WRITE / |{ ps_memo-belnr } GS_KNA1-STCD3 [{ gs_kna1-stcd3 }] GS_HEAD-STCD3 [{ ps_head-stcd3 }]|.
`);

export const variants = {
  '1-before': { overlay: ['steps/1-before'] },
  '2-fixed': {},
  trace: { overlay: ['steps/1-before'], change: { ...noTests, [F01]: trace }, lint: false },
};

const both = ['1-before', '2-fixed'];
const memos = (inputs) => ({ program: 'zfif_credit_memo', today: '20280214', time: '100000', inputs: { p_bukrs: '1000', ...inputs } });
const february = memos({ s_budat: [['I', 'BT', '20280201', '20280211']] });
export const cases = {
  form: { text: 'what reaches the interface of the form: the memos of 1 to 11 February', variants: both, ...february },
  alone: { text: 'the same program with one memo only', variants: ['1-before'], ...memos({ s_budat: [['I', 'BT', '20280201', '20280211']], s_belnr: [['I', 'EQ', '1600000009']] }) },
  trace: { text: 'the two values on their way through FORM fill_head, before the fix', variants: ['trace'], ...february },
  since: { text: 'every memo of chapters 4 and 10 in one run', variants: both, ...memos({ s_budat: [['I', 'BT', '20271201', '20280211']] }) },
  test: { text: 'the unit tests before and after the fix', variants: both, tests: 'ltc_fill_head' },
};
