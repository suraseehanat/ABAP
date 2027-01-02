// The night job of chapter 12. Each case runs its jobs one after the other on one database: see functions.mjs.
const unused = ['', '_f01', '_sel', '_t99', '_top'].map((part) => `zsdb_order_upload${part}.prog.abap`);
const overlay = ['../ch11/src'];

export const variants = {
  '1-before': { overlay: [...overlay, 'steps/1-before'], leaveOut: [...unused, ...['_top', '_chk', '_f01', '_t99'].map((part) => `zsdi_order_file${part}.prog.abap`)] },
  '2-moved': { overlay: [...overlay, 'steps/2-moved'], leaveOut: unused },       // its decisions, for the tests
  '3-fixed': { overlay, leaveOut: unused },
};

const program = 'zsim_nights';
const p_date = '20280228';
const firstOrder = 15121;
const night = { date: '20280229', time: '013000', inputs: { p_date }, prepare: (w) => w.put(p_date) };
const again = { date: '20280229', time: '073200', inputs: { p_date }, prepare: (w) => w.sell('FG-CABINET-004') };
const both = ['1-before', '3-fixed'];

export const cases = {
  monday: { text: 'stopped at 01:30, repeated at 07:32, in the old program', variants: ['1-before'], program, firstOrder, jobs: [night, again] },
  same: { text: 'the same two runs and a third one, in the new program in S4Q', variants: ['3-fixed'], program, system: 'S4Q', firstOrder: 15141, jobs: [night, again, { ...again, time: '090000', prepare: undefined }] },
  once: { text: 'nothing goes wrong, then the same file comes back', variants: ['3-fixed'], program, system: 'S4Q', firstOrder: 15141, jobs: [
    { ...night, prepare: (w) => { w.put(p_date); return w.sell('FG-CABINET-004'); } }, { ...again, prepare: (w) => w.put(p_date) }] },
  march: { text: '1 March in S4P: the log is filled, then the file of 29 February', variants: ['3-fixed'], program, data: 'march', firstOrder: 15130, jobs: [
    { date: '20280301', time: '100500', user: 'SDUSER01', inputs: { p_date, p_seen: 'X' }, prepare: (w) => w.put(p_date) },
    { date: '20280301', time: '101200', inputs: { p_date: '20280229' }, prepare: (w) => w.put('20280229') },
    { date: '20280301', time: '104000', user: 'SDUSER01', inputs: { p_date: '20280229', p_seen: 'X' } },
  ] },
  missing: { text: 'no file that night', variants: both, program, jobs: [{ ...night, prepare: undefined }] },
  badfile: { text: 'two Excel files put together, with everything that goes wrong', variants: ['3-fixed'], program, system: 'S4Q', firstOrder: 15147, jobs: [{ ...night, inputs: { p_date: '20280225' }, prepare: (w) => w.put('20280225') }] },
  thai: { text: 'the file of 28 February in a Thai code page', variants: both, program, jobs: [{ ...night, prepare: (w) => w.putThai(p_date) }] },
  locked: { text: 'started while another run is still working', variants: ['3-fixed'], program, jobs: [{ ...night, prepare: (w) => { w.put(p_date); w.lockedBy = 'BATCHUSER'; } }] },
  parse: { text: 'unit tests of a line', variants: ['2-moved', '3-fixed'], tests: 'ltc_line' },
  known: { text: 'unit tests of a PO that has an order', variants: ['2-moved', '3-fixed'], tests: 'ltc_known_po' },
};
