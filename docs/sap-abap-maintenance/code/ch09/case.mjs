const program = 'zsdr_open_order.prog.abap';
const change = (...edits) => ({ [program]: (source) => edits.reduce((text, edit) => edit(text), source) });
const without = (part) => (source) => source.replace(part, '');

// One of the three places forgotten
const noCatalog = without("    'EDATU'  'Conf. date'  ' ',\n");
const noValue = without('        gt_list-edatu = gs_schedule-edatu.\n');
const wrongName = (source) => source.replace("'EDATU'  'Conf. date'", "'EDATUM' 'Conf. date'");
const noReference = (source) => source.replace("      gt_fcat-qfieldname = 'VRKME'.\n", '').replace("      gt_fcat-cfieldname = 'WAERK'.\n", '');
// Which date: every schedule line, the first one first;  and the first confirmed one
const earliest = (source) => source.replace('IF gs_schedule-edatu > gt_list-edatu.', 'IF gt_list-edatu IS INITIAL OR gs_schedule-edatu < gt_list-edatu.');
const anyLine = (source) => source.replace('\n      AND bmeng > 0', '');
// VBEP joined to the first SELECT instead of read on its own
const join = (source) => source.replace('AND vbup~posnr = vbap~posnr\n', '$&    INNER JOIN vbep ON vbep~vbeln = vbap~vbeln\n                   AND vbep~posnr = vbap~posnr\n')
  .replace("AND vbup~lfsta <> 'C'.", "AND vbup~lfsta <> 'C'\n      AND vbep~bmeng > 0.");
// CALL TRANSACTION cannot run here: write what VA03 would get
const noVa03 = (source) => source.replace(/ {2}TRY\.\n {6}CALL TRANSACTION[\s\S]*?ENDTRY\.\n/, "  WRITE / |  VA03 { pv_vbeln }|.\n");

export const variants = {
  '1-before': { overlay: ['../ch08/src'] },
  '2-no-catalog': { change: change(noCatalog), lint: false },
  '2-no-value': { change: change(noValue), lint: false },
  '2-wrong-name': { change: change(wrongName), lint: false },
  '2-no-reference': { change: change(noReference), lint: false },
  '3-any-line': { change: change(anyLine, earliest), lint: false },
  '3-first': { change: change(earliest), lint: false },
  '3-join': { change: change(join), lint: false },
  '4-final': {},
  '4-click': { change: change(noVa03), lint: false },
};

const list = { program: 'zsdr_open_order', today: '20280210' };
// The layout that SDUSER01 saved as default before the change: the columns of that day, in the order SDUSER01 likes
const layout = { name: 'MORNING', columns: ['VBELN', 'POSNR', 'VDATU', 'LATE', 'NAME1', 'OPNQTY', 'VRKME', 'OPNVAL', 'WAERK'] };
export const cases = {
  list: { text: 'the list of 10 February 2028', variants: ['1-before', '4-final'], sql: true, ...list },
  forgotten: { text: 'one place forgotten: field catalog, value, or the name', variants: ['2-no-catalog', '2-no-value', '2-wrong-name'], ...list },
  dates: { text: 'first schedule line, first confirmed one, last confirmed one', variants: ['3-any-line', '3-first', '4-final'], ...list },
  join: { text: 'VBEP joined: one order gone, one counted twice', variants: ['3-join'], ...list },
  yen: { text: 'order 15007 in yen, without and with the reference fields', variants: ['2-no-reference', '4-final'], data: 'withYen', ...list },
  layout: { text: 'SDUSER01, who has a default layout from before', variants: ['1-before', '4-final'], user: 'SDUSER01', layout, ...list },
  click: { text: 'click on an order, on a subtotal, on another column', variants: ['4-click'], clicks: [{ line: 9, field: 'VBELN' }, { line: 11, field: 'VBELN' }, { line: 9, field: 'NAME1' }], ...list },
  schedule: { text: 'every schedule line of order 15006 (cl_salv_table)', variants: ['4-final'], program: 'zsdr_schedule', today: '20280210', inputs: { s_vbeln: [['I', 'EQ', '0000015006']] } },
};
