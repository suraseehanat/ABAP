// What most people write first: the date is sorted, two orders of one day are not
const dateOnly = { 'zmmr_last_price_f01.prog.abap': (source) => source.replace('BY matnr bedat ebeln ebelp.', 'BY matnr bedat.') };
// What the debugger shows in GT_ITEM after the SELECT, written out
const trace = { 'zmmr_last_price_f01.prog.abap': (source) => source.replace('FORM build_list.\n', `$&\
  LOOP AT gt_item INTO gs_item.
    WRITE / |GT_ITEM[{ sy-tabix }] { gs_item-matnr } { gs_item-ebeln } { gs_item-bedat } { gs_item-netpr }|.
  ENDLOOP.
`) };

export const variants = {
  '1-before': { overlay: ['steps/1-before'] },
  '2-date-only': { change: dateOnly, lint: false },
  '3-fixed': {},
  trace: { overlay: ['steps/1-before'], change: trace, lint: false },
};

const list = { program: 'zmmr_last_price', today: '20280403', user: 'MMUSER01', inputs: { s_bedat: [['I', 'BT', '20280101', '20280403']] } };
export const cases = {
  key: { text: 'the rows arrive in key order, as the old database gave them', variants: ['1-before', '3-fixed'], ...list, data: 'keyOrder' },
  other: { text: 'the same rows arrive in another order', variants: ['1-before', '3-fixed'], ...list, data: 'otherOrder' },
  trace: { text: 'the rows of GT_ITEM after the SELECT', variants: ['trace'], ...list, data: 'otherOrder' },
  test: { text: 'the unit tests before and after the fix', variants: ['1-before', '2-date-only', '3-fixed'], tests: 'ltc_last_price' },
};
