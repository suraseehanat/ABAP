const program = 'zsdr_cust_total';
const main = `${program}.prog.abap`;
const before = { overlay: ['steps/1-before'], leaveOut: [`${program}_t99.prog.abap`] };
// Each edit is a line of the program and what comes instead of it, $& is the line itself
const edit = (...edits) => ({ [main]: (source) => edits.reduce((text, [line, instead]) => {
  if (text.split(line).length !== 2) throw new Error(`${main}: this line is not there exactly once: ${line}`);
  return text.replace(line, instead);
}, source) });
const DATA = '      gv_opnval TYPE vbap-netwr.\n';
const ADD = '        gs_total-opnval = gs_total-opnval + gv_opnval.\n';
const ITEM = '{ gs_vbap-vbeln+5(5) }/{ gs_vbap-posnr+4(2) }';

// What a watchpoint on GS_TOTAL-OPNVAL sees: it stops when the value changes and the condition on GS_TOTAL-KUNNR is true
const watch = edit(
  [DATA, '$&DATA: zold TYPE vbak-netwr, zstop TYPE i, zshort TYPE i.\n'],
  [ADD, `        zold = gs_total-opnval.
$&        IF gs_total-opnval <> zold AND gs_total-kunnr = '0000200002'.
          zstop = zstop + 1.
          WRITE: / |stop { zstop }: ${ITEM} ordered { gs_vbap-kwmeng DECIMALS = 0 } status { gs_vbup-lfsta }|,
                 |, old { zold } new { gs_total-opnval } GV_OPNVAL { gv_opnval }|.
        ENDIF.
        IF gs_total-opnval <> zold AND gs_total-kunnr = '200002'.
          zshort = zshort + 1.
        ENDIF.
`],
  ['    PERFORM show_result.\n', "$&    WRITE / |stops when the condition says '200002': { zshort }|.\n"],
);
// The same for GV_OPNVAL without a condition, and whether FORM open_value ran in the pass
const source = edit(
  [DATA, '$&DATA: zold TYPE vbak-netwr, zran TYPE string.\n'],
  ['        READ TABLE gt_vbup INTO gs_vbup\n', "        zold = gv_opnval.\n        zran = 'skipped'.\n$&"],
  ['          PERFORM open_value.\n', "$&          zran = 'ran'.\n"],
  [ADD, `        WRITE / |${ITEM} status { gs_vbup-lfsta }, open_value { zran }: GV_OPNVAL { zold } to { gv_opnval }|.
        IF zold <> gv_opnval.
          WRITE ', stop'.
        ENDIF.
$&`],
);
// Somebody sets GV_OPNVAL to 0 in the debugger before the line that adds it, for the item that is delivered in full
const whatIf = edit([ADD, `        IF gs_vbap-vbeln = '0000015002' AND gs_vbap-posnr = '000020'.
          gv_opnval = 0.
        ENDIF.
$&`]);

export const variants = {
  '1-before': before,
  '2-tested': { overlay: before.overlay, change: { [main]: (text) => `${text}\nINCLUDE ${program}_t99.\n` } },
  '3-fixed': {},
  watch: { ...before, change: watch, lint: false },
  source: { ...before, change: source, lint: false },
  'what-if': { ...before, change: whatIf, lint: false },
  callers: { change: edit(...['read_orders', 'show_result'].map((form) => [`\nFORM ${form}.\n`, `$&  WRITE / 'in ${form}:'.\n`])), lint: false },
  job: { change: edit(['START-OF-SELECTION.\n', "$&  sy-batch = 'X'.\n"]), lint: false },
  'open-order': { overlay: ['../base'], lint: false },
};

const monday = { program, today: '20280117' };
const only = (kunnr) => ({ s_kunnr: [['I', 'EQ', kunnr]] });
const tuesday = { program, today: '20280118', data: 'later' };
export const cases = {
  list: { text: 'open value per customer on 17 January 2028, before and after the fix', variants: ['1-before', '3-fixed'], ...monday },
  one: { text: 'the same for customer 200002 alone', variants: ['1-before'], ...monday, inputs: only('0000200002') },
  compare: { text: 'the same orders in ZSDR_OPEN_ORDER', variants: ['open-order'], ...monday, program: 'zsdr_open_order' },
  watch: { text: 'the stops of the watchpoint on GS_TOTAL-OPNVAL for customer 200002', variants: ['watch'], ...monday },
  source: { text: 'the stops of a watchpoint on GV_OPNVAL, all customers', variants: ['source'], ...monday },
  'what-if': { text: 'GV_OPNVAL set to 0 in the debugger for 15002/20', variants: ['what-if'], ...monday },
  test: { text: 'the unit tests before and after the fix', variants: ['2-tested', '3-fixed'], tests: 'ltc_add_up' },
  message: { text: 'customer 200004 on 18 January: which FORM sends the message', variants: ['callers'], ...tuesday, inputs: only('0000200004') },
  later: { text: 'the same customer with requested dates up to 4 February', variants: ['3-fixed'], ...tuesday, inputs: { ...only('0000200004'), s_vdatu: [['I', 'BT', '20140101', '20280204']] } },
  job: { text: 'the list that the background job writes', variants: ['job'], ...monday },
};
