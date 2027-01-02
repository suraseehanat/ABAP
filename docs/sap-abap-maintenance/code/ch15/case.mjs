const F01 = 'zfir_ar_aging_f01.prog.abap';
const cut = (from, to = '') => (source) => source.replaceAll(from, to);
// The headings as request S4DK900301 carried them: only S4DK900307 changed them
const oldHeadings = (source) => [["'Late 1-30' ", "'1-30'      "], ["'Late 31-60'", "'31-60'     "], ["'Late 61-90'", "'61-90'     "], ["'Late 90+'  ", "'Over 90'   "]]
  .reduce((s, [now, before]) => s.replace(now, before), source);
const broken = (change) => ({ change: { [F01]: change }, lint: false });
// SY-SUBRC of both checks as another user would get it: outside SAP the statement itself always answers 0
const asUser = (...answers) => (source) => answers.reduce((s, rc, i) =>
  s.replace(`ID '${['BUKRS', 'KOART'][i]}' FIELD ${['p_bukrs', "'D'"][i]}\n    ID 'ACTVT' FIELD '03'.\n  gs_right-subrc  = sy-subrc.`,
    (all) => all.replace('= sy-subrc.', `= ${rc}.`)), source);

export const variants = {
  '1-before': { overlay: ['../ch14/src', 'steps/1-before'] },
  '2-checked': { change: { [F01]: oldHeadings } },
  '3-headings': {},
  'company-2000': broken(asUser(4, 0)),       // an accountant of company code 2000
  sales: broken(asUser(12, 12)),              // a user of the sales department
  'only-4': broken(cut('WHERE subrc <> 0', 'WHERE subrc = 4')),
  typo: broken(cut("ID 'BUKRS'", "ID 'BUKSR'")),
};

const today = '20280320';
const unit = { tests: true, today };
const list = { program: 'zfir_ar_aging', today, inputs: { p_keyda: '20280131' } };
const find = (p_bukrs, p_ref) => ({ program: 'zfir_find_ref', today, inputs: { p_bukrs, p_ref } });
const escape = "x%' OR BUKRS LIKE '1";

export const cases = {
  test: { text: 'the unit tests', variants: ['1-before', '2-checked', '3-headings'], ...unit },
  aging: { text: 'the aging list', variants: ['1-before', '2-checked', '3-headings'], ...list },
  refused: { text: 'the same screen for users without the right', variants: ['company-2000', 'sales'], ...list },
  broken: { text: 'the decision broken on purpose', variants: ['only-4', 'typo'], ...unit },
  silent: { text: 'one customer left out without a word', variants: ['3-headings'], ...list, inputs: { ...list.inputs, s_kunnr: [['E', 'EQ', '0000200002']] } },
  find: { text: 'company code 1000, reference 7012', variants: ['1-before', '3-headings'], ...find('1000', '7012') },
  inject: { text: 'company code 2000, SQL typed into the reference field', variants: ['1-before', '3-headings'], ...find('2000', escape) },
};
