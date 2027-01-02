const program = 'zmmr_open_po.prog.abap';
const edit = (from, to) => ({ [program]: (source) => source.replace(from, to) });
// What the LOOP does with every row of GT_LIST, written out
const trace = edit(/  LOOP AT gt_list\.[\s\S]*?  ENDLOOP\./, `\
  LOOP AT gt_list.
    WRITE: / |row { sy-tabix } { gt_list-lifnr } { gt_list-ebeln } { gt_list-ebelp } open { gt_list-opnqty }:|.
    AT NEW lifnr.
      WRITE ' AT NEW'.
    ENDAT.
    IF NOT gt_list-opnqty > 0.
      WRITE ' CHECK leaves'.
    ENDIF.
    CHECK gt_list-opnqty > 0.
    ADD gt_list-opnval TO gv_vsum.
    WRITE: ' sum', gv_vsum.
    AT END OF lifnr.
      WRITE: ' AT END OF prints', gv_vsum.
      CLEAR gv_vsum.
    ENDAT.
  ENDLOOP.`);

// The fix that only cures the vendor that was reported
const halfFix = edit('    AT NEW lifnr.\n', '$&      CLEAR gv_vsum.\n');

// The well meant [] at the CLEAR in READ_ORDERS, which empties the table in every pass
const bodyCleared = edit('CLEAR: gt_list, eket.', 'CLEAR: gt_list[], eket.');

export const variants = {
  '1-before': { overlay: ['steps/1-before'] },
  '2-fixed': {},
  'half-fix': { overlay: ['steps/1-before'], change: halfFix, lint: false },
  'body-cleared': { change: bodyCleared, lint: false },
  trace: { overlay: ['steps/1-before'], change: trace, lint: false },
};

const list = { program: 'zmmr_open_po', today: '20280113' };
export const cases = {
  list: { text: 'the list of Thursday, 13 January 2028, before and after the fix', variants: ['1-before', '2-fixed'], ...list },
  wednesday: { text: 'the day before, when the office chairs had not arrived', variants: ['1-before'], ...list, today: '20280112', data: 'wednesday' },
  trace: { text: 'what the LOOP does with every row before the fix', variants: ['trace'], ...list },
  'half-fix': { text: 'the fix that clears the sum in AT NEW: one vendor still has no total', variants: ['half-fix'], ...list },
  'body-cleared': { text: 'CLEAR gt_list[] in place of CLEAR gt_list: one row is left', variants: ['body-cleared'], ...list },
  today: { text: 'the same list from the program with the current forms', variants: ['2-fixed'], ...list, program: 'zmmr_open_po_today' },
};
