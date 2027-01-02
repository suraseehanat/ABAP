export const variants = {
  '1-active': { overlay: ['../base'] },
  '2-left-behind': { overlay: ['steps/1-left-behind'] },
  '3-fixed': {},
};
export const cases = {
  list: {
    text: 'the version that runs, the unfinished one somebody left behind, and the corrected heading',
    variants: ['1-active', '2-left-behind', '3-fixed'], program: 'zsdr_open_order', today: '20280111',
  },
};
