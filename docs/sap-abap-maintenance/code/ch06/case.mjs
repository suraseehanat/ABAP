const noTests = ['zppr_scrap_rate_t99.prog.abap'];
// What the dump keeps of the row that was being calculated, written out for every row
const trace = {
  'zppr_scrap_rate.prog.abap': (source) => source.replace('    gv_rate = gv_scrap', `\
    WRITE / |SY-TABIX { sy-tabix } { gs_order-aufnr } GV_SCRAP { gv_scrap } IGMNG { gs_order-igmng } GV_RATE { gv_rate }|.
$&`),
};

export const variants = {
  '1-before': { overlay: ['steps/1-before'], leaveOut: noTests },
  'empty-catch': { overlay: ['steps/empty-catch'], leaveOut: noTests },
  '2-moved': { overlay: ['steps/2-moved'] },
  '3-fixed': {},
  trace: { overlay: ['steps/1-before'], leaveOut: noTests, change: trace, lint: false },
};

const night = { program: 'zppr_scrap_rate', today: '20280120', time: '020000', user: 'BATCHUSER',
  inputs: { p_werks: '1000', s_gstrp: [['I', 'BT', '20280101', '20280119']] } };
export const cases = {
  night: { text: 'the night job of 20.01.2028, before and after the fix', variants: ['1-before', 'empty-catch', '3-fixed'], ...night },
  yesterday: { text: 'the night job of 19.01.2028, which did not fail', variants: ['1-before', '3-fixed'], ...night,
    today: '20280119', data: 'yesterday', inputs: { p_werks: '1000', s_gstrp: [['I', 'BT', '20280101', '20280118']] } },
  meanwhile: { text: 'run by hand for the morning meeting, before the fix: orders that start by 17.01.2028', variants: ['1-before'], ...night,
    inputs: { p_werks: '1000', s_gstrp: [['I', 'BT', '20280101', '20280117']] } },
  trace: { text: 'the values at the division, row by row, until it fails', variants: ['trace'], ...night },
  test: { text: 'the unit tests before and after the fix', variants: ['2-moved', '3-fixed'], tests: 'ltc_calc_rate' },
};
