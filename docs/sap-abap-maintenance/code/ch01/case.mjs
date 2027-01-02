// Chapter 1 runs the program as it was taken over. s_vdatu keeps its default row, 01.01.2014 to today + 14.
const program = { variants: ['base'], program: 'zsdr_open_order', sql: true };
export const variants = { base: { overlay: ['../base'] } };
export const cases = {
  first: { text: 'the first run on 10 January 2028, customer 200002 only', ...program, today: '20280110', inputs: { s_kunnr: [['I', 'EQ', '0000200002']] } },
  list: { text: 'the list on the morning of 10 January 2028', ...program, today: '20280110' },
  wide: { text: 'the same morning with requested dates up to 31 January', ...program, today: '20280110', inputs: { s_vdatu: [['I', 'BT', '20280125', '20280131']] } },
  tomorrow: { text: 'the same data and the same program one day later', ...program, today: '20280111' },
};
