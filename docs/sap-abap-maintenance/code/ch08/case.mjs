const program = 'zsdr_open_order.prog.abap';
const change = (...edits) => ({ [program]: (source) => edits.reduce((text, edit) => edit(text), source) });
// The heading that chapter 2 corrected in January; code/base still has it as it was handed over
const january = (source) => source.replace("'Delivary'    ' '", "'Delivered'   ' '");

// Writes, instead of the list, how often a SELECT ran and how many rows came back (sy-dbcnt), per table
const count = (source) => source
  .replace(/^( *)SELECT (?!-)[^.]*\bFROM (\w+)[^.]*\./gm, (statement, indent, first) => {
    const tables = [first, ...[...statement.matchAll(/JOIN (\w+)/g)].map((m) => m[1])].join(' + ').toUpperCase();
    const add = `\n${indent}gt_count-tables = '${tables}'.\n${indent}gt_count-selects = 1.\n${indent}gt_count-dbrows = sy-dbcnt.\n${indent}COLLECT gt_count.`;
    return /SINGLE|INTO TABLE/.test(statement) ? statement + add : `${statement}\n*later ${add.replaceAll('\n', '§')}`;
  })
  .replace(/\n\*later (.*)([\s\S]*?ENDSELECT\.)/g, (_, add, loop) => loop + add.replaceAll('§', '\n'))
  .replace('\nSELECTION-SCREEN BEGIN', `
DATA: BEGIN OF gt_count OCCURS 0,
        tables(20) TYPE c,
        selects TYPE i,
        dbrows TYPE i,
      END OF gt_count.

SELECTION-SCREEN BEGIN`)
  .replace('  PERFORM show_list.\n', `  LOOP AT gt_count.
    WRITE / |{ gt_count-tables WIDTH = 20 } { gt_count-selects WIDTH = 5 } SELECT { gt_count-dbrows WIDTH = 5 } rows|.
  ENDLOOP.
`);
// The tempting shortcut: start 30 days ago instead of in 2014
const narrow = (source) => source.replace("s_vdatu-low    = '20140101'.", 's_vdatu-low    = sy-datum - 30.');
const noGuard = (source) => source.replace(/ {2}IF gt_item IS INITIAL\.\n {4}RETURN\.\n {2}ENDIF\.\n/, '');

export const variants = {
  '1-before': { overlay: ['../base'], change: change(january) },
  '1-narrow': { overlay: ['../base'], change: change(january, narrow), lint: false },
  '2-join': { overlay: ['steps/2-join'] },
  // FOR ALL ENTRIES: the simulation drops equal rows only when the target is a standard table, SAP always does
  '3-no-key': { overlay: ['steps/3-no-key'] },
  '4-final': {},
  '1-before-count': { overlay: ['../base'], change: change(january, count), lint: false },
  '2-join-count': { overlay: ['steps/2-join'], change: change(count), lint: false },
  '4-final-count': { change: change(count), lint: false },
  '4-no-guard-count': { change: change(noGuard, count), lint: false },
};

const list = { program: 'zsdr_open_order', today: '20280207' };
const before = ['1-before', '4-final'];
const counted = ['1-before-count', '2-join-count', '4-final-count'];
export const cases = {
  list: { text: 'the list of 7 February 2028, 600 old orders', variants: ['1-before', '2-join', '3-no-key', '4-final'], sql: true, ...list },
  grow300: { text: 'the same list when there are 300 old orders', variants: before, data: 'old300', sql: true, ...list },
  grow0: { text: 'the same list when there are no old orders', variants: before, data: 'january', sql: true, ...list },
  narrow: { text: 'only requested dates of the last 30 days', variants: ['1-narrow'], sql: true, ...list },
  rows: { text: 'SELECTs and rows per table', variants: counted, ...list },
  twice: { text: 'an order that was delivered twice with the same quantity', variants: ['1-before', '3-no-key', '4-final'], data: 'twice', ...list },
  none: { text: 'a customer without open items', variants: ['4-final-count', '4-no-guard-count'], ...list, inputs: { s_kunnr: [['I', 'EQ', '0000200011']] } },
};
