const F01 = 'zfir_ar_aging_f01.prog.abap';
const cut = (from, to = '') => (source) => source.replaceAll(from, to);

export const variants = {
  '1-before': { overlay: ['steps/1-before'] },
  '2-cleared': { overlay: ['steps/2-cleared'] },
  '3-sign': { overlay: ['steps/3-sign'] },
  '4-fixed': {},
  // ways that look right and are not
  'no-budat': { overlay: ['steps/3-sign'], change: { [F01]: cut('      AND i~budat <= p_keyda\n') }, lint: false },
  distinct: { overlay: ['steps/3-sign'], change: { [F01]: cut('SELECT i~bukrs', 'SELECT DISTINCT i~bukrs') }, lint: false },
  dedupe: { overlay: ['steps/3-sign'], change: { [F01]: cut('FORM set_sign_and_days.\n', `FORM set_sign_and_days.
  SORT gt_item BY bukrs belnr gjahr buzei.
  DELETE ADJACENT DUPLICATES FROM gt_item COMPARING bukrs belnr gjahr buzei.
`) }, lint: false },
};

const steps = ['1-before', '2-cleared', '3-sign', '4-fixed'];
const report = (more = {}) => ({ program: 'zfir_ar_aging', today: '20280201', time: '101500', inputs: { p_keyda: '20280131', ...more } });

export const cases = {
  expected: { text: 'what FBL5N shows: open items at 31.01.2028, counted without the program', variants: ['4-fixed'], ...report(), program: 'zsim_fbl5n' },
  aging: { text: 'the aging list after every step', variants: steps, ...report() },
  items: { text: 'the same as single items', variants: steps, ...report({ p_items: 'X' }) },
  evening: { text: 'run on the evening of 31.01., before the payment', variants: ['1-before', '4-fixed'], ...report(), today: '20280131', time: '180000', data: 'evening' },
  clerk: { text: 'run by clerk 11 for the own customers', variants: ['1-before'], ...report({ s_busab: [['I', 'EQ', '11']] }) },
  budat: { text: 'BSAD read without the posting date, signs already right', variants: ['no-budat'], ...report() },
  distinct: { text: 'SELECT DISTINCT against the double rows', variants: ['distinct'], ...report() },
  dedupe: { text: 'DELETE ADJACENT DUPLICATES against the double rows', variants: ['dedupe'], ...report({ p_items: 'X' }) },
};
