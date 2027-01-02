// What VA01 would get, written out, and what the screen of that user makes of the date and the quantity.
// CALL TRANSACTION cannot run outside SAP: no case ever reaches it.
const show = (after) => (source) => {
  const call = after ? '    PERFORM call_va01 CHANGING lv_rc.' : '    PERFORM call_va01.';
  return `${source.replace(call, `    PERFORM zsim_show.${after ? '\n    CONTINUE.' : ''}`)}
FORM zsim_show.
  DATA: lv_date TYPE d, lv_menge LIKE vbap-kwmeng.
  WRITE: / |--- { gt_po-bstkd }|.
  LOOP AT gt_bdc.
    CHECK gt_po-bstkd = 'PO-2028-0041' OR gt_bdc-fnam CP 'RV45A-K*'.
    WRITE: / |{ gt_bdc-program WIDTH = 10 }{ gt_bdc-dynpro WIDTH = 6 }{ gt_bdc-dynbegin WIDTH = 3 }{ gt_bdc-fnam WIDTH = 18 }{ gt_bdc-fval }|.
    IF gt_bdc-fnam = 'RV45A-KETDAT'.
      CALL FUNCTION 'CONVERT_DATE_TO_INTERNAL' EXPORTING date_external = gt_bdc-fval IMPORTING date_internal = lv_date EXCEPTIONS date_external_is_invalid = 1.
      IF sy-subrc = 0. WRITE: / |          screen reads { lv_date DATE = ISO }|. ELSE. WRITE: / '          screen refuses it'. ENDIF.
    ELSEIF gt_bdc-fnam CP 'RV45A-KWMENG*'.
      CALL FUNCTION 'ZSIM_SCREEN_QUANTITY' EXPORTING input = gt_bdc-fval IMPORTING output = lv_menge.
      WRITE: / |          screen reads { lv_menge DECIMALS = 0 }|.
    ENDIF.
  ENDLOOP.
ENDFORM.
`;
};
// the program opens with the comparison: make VA01 the way in
const sel = { 'zsdb_order_upload_sel.prog.abap': (source) => source.replace("p_comp RADIOBUTTON GROUP way DEFAULT 'X'", 'p_comp RADIOBUTTON GROUP way').replace('p_bdc  RADIOBUTTON GROUP way', "p_bdc  RADIOBUTTON GROUP way DEFAULT 'X'") };
const f01 = 'zsdb_order_upload_f01.prog.abap';
const create = 'zsdb_order_create.prog.abap';

export const variants = {
  '1-before': { overlay: ['steps/1-before'], leaveOut: ['zsdb_order_types.prog.abap', create] },       // as it was taken over, plus the tests
  '2-fixed': {},
  'show-before': { overlay: ['steps/1-before'], leaveOut: ['zsdb_order_types.prog.abap', create], change: { [f01]: show(false) }, lint: false },
  'show-fixed': { change: { ...sel, [f01]: show(true) }, lint: false },
  'no-commit': { change: { [create]: (source) => source.replace("'BAPI_TRANSACTION_COMMIT'", "'BAPI_TRANSACTION_ROLLBACK'") }, lint: false },
  report: { overlay: ['../base'], lint: false },                                                      // ZSDR_OPEN_ORDER of chapter 1
};

const today = '20280221';
const file = { p_file: 'C:\\orders\\bom_20280221.csv' };
const program = 'zsdb_order_upload';
const bdc = (user) => ({ text: `BDCDATA when ${user} runs it, before and after`, variants: ['show-before', 'show-fixed'], program, user, today, inputs: file });
const tests = (user) => ({ text: `unit tests run by ${user}, before and after`, variants: ['1-before', '2-fixed'], tests: 'ltc_screen_values', user, today });

export const cases = {
  report: { text: 'open orders of customer 200001 on 21 February', variants: ['report'], program: 'zsdr_open_order', today, inputs: { s_kunnr: [['I', 'EQ', '0000200001']] } },
  compare: { text: 'the file against the orders of that morning', variants: ['2-fixed'], program, today, inputs: { ...file, p_comp: 'X' } },
  bdc01: bdc('SDUSER01'),
  bdc02: bdc('SDUSER02'),
  bdcdev: bdc('DEVUSER01'),
  test01: tests('SDUSER01'),
  test02: tests('SDUSER02'),
  messages: { text: 'the messages of VA01 become a number or a reason', variants: ['2-fixed'], tests: 'ltc_messages', today },
  bapitest: { text: 'the BAPI way, test run', variants: ['2-fixed'], program, today, data: 'empty', inputs: { ...file, p_comp: '', p_bapi: 'X' } },
  bapi: { text: 'the BAPI way, orders created', variants: ['2-fixed'], program, today, data: 'empty', firstOrder: 15111, inputs: { ...file, p_comp: '', p_bapi: 'X', p_test: '' } },
  nocommit: { text: 'the same without the commit', variants: ['no-commit'], program, today, data: 'empty', firstOrder: 15111, inputs: { ...file, p_comp: '', p_bapi: 'X', p_test: '' } },
};
