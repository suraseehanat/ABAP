import { readFileSync } from 'node:fs';

const F01 = 'zfir_ar_aging_f01.prog.abap';
const T99 = 'zfir_ar_aging_t99.prog.abap';
const moved = (file) => () => readFileSync(new URL(`steps/3-moved/${file}`, import.meta.url), 'utf8');
const cut = (from, to = '') => (source) => source.replaceAll(from, to);
const pinned = ['../ch07/src', 'steps/2-pinned'];
const afterMoves = [...pinned, 'steps/3-moved'];
const newFields = 'i~zfbdt i~zbd1t i~zbd2t i~zbd3t\n         i~rebzg i~rebzj i~rebzz ';
// The finished program, broken on purpose in one place: which test notices?
const broken = (change) => ({ change: { [F01]: change }, lint: false });

export const variants = {
  '1-before': { overlay: ['../ch07/src'], leaveOut: [T99] },
  '2-pinned': { overlay: pinned },
  '3-moved': { overlay: afterMoves },
  '4-red': { change: { [F01]: moved(F01) } },         // the new tests, the calculation of today
  '5-changed': {},
  'old-tests': { change: { [T99]: moved(T99) } },     // the tests of step 3, the new calculation
  'lost-clear': { overlay: afterMoves, ...broken(cut('    CLEAR gs_aging.\n')) },
  'only-days-1': broken((s) => cut('zbd3t > 0', 'zbd3t < 0')(cut('zbd2t > 0', 'zbd2t < 0')(s))),
  'no-year': broken(cut('               gjahr = ps_item-rebzj\n')),
  'edge': broken(cut('ps_item-days <= 0.', 'ps_item-days < 0.')),
  'sign-by-type': broken(cut("    IF gs_item-shkzg = 'H'.", "    IF gs_item-blart = 'DG'.")),
  'no-name': broken(cut('    gs_aging-name1 = gs_item-name1.\n')),
  // the second SELECT, the one that reads BSAD, left without the new fields
  'one-select': broken((s) => { const at = s.lastIndexOf(newFields); return s.slice(0, at) + s.slice(at + newFields.length); }),
  calendar: { change: { [T99]: cut("p_keyda = '20280131'.", 'p_keyda = sy-datum.') }, lint: false },
  'no-setup': { change: { [T99]: (s) => s.replace('    CLEAR gt_aging.\n', '') }, lint: false },
};

const today = '20280313';
const unit = { tests: true, today };
const list = { program: 'zfir_ar_aging', today, inputs: { p_keyda: '20280131' } };

export const cases = {
  test: { text: 'the unit tests after every step', variants: ['2-pinned', '3-moved', '4-red', '5-changed'], ...unit },
  aging: { text: 'the aging list before and after', variants: ['1-before', '3-moved', '5-changed'], ...list },
  items: { text: 'the same as single items', variants: ['1-before', '5-changed'], ...list, inputs: { ...list.inputs, p_items: 'X' } },
  'lost-clear': { text: 'the tests after a move that lost a CLEAR', variants: ['lost-clear'], ...unit },
  'old-tests': { text: 'the tests of step 3 against the new calculation', variants: ['old-tests'], ...unit },
  broken: { text: 'the program broken on purpose in one place', variants: ['only-days-1', 'no-year', 'edge', 'sign-by-type', 'no-name', 'one-select'], ...unit },
  'one-select': { text: 'the list of the last one, which no test notices', variants: ['one-select'], ...list },
  calendar: { text: 'key date from SY-DATUM, run on 31.01.2028', variants: ['calendar'], ...unit, today: '20280131' },
  tomorrow: { text: 'the same tests one day later', variants: ['calendar'], ...unit, today: '20280201' },
  'no-setup': { text: 'setup that does not clear the result table', variants: ['no-setup'], ...unit },
};
