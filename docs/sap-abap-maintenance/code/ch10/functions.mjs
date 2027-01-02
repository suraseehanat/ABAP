// Smart Forms cannot run here. SSF_FUNCTION_MODULE_NAME answers with a made up name, and the function module of that
// name writes what came in at its interface: the values the form would print. Nothing here knows pages or windows.
const FORM = 'ZFI_CREDIT_MEMO';
const FM = '/1BCDWB/SF00000217';
const write = (text) => abap.statements.write(new abap.types.String().set(text), { newLine: true });
const day = (d) => `${d.slice(6)}.${d.slice(4, 6)}.${d.slice(0, 4)}`;
let forms = 0;

export const functions = {
  async SSF_FUNCTION_MODULE_NAME({ exporting, importing }) {
    const found = exporting.formname.get().trim() === FORM;
    if (found) {
      importing.fm_name.set(FM);
      write(`${FORM} = ${FM}`);
    }
    abap.builtin.sy.get().subrc.set(found ? 0 : 1);
  },
  async [FM]({ exporting, importing, tables }) {
    const control = exporting.control_parameters.get();
    const head = Object.fromEntries(Object.entries(exporting.is_head.get()).map(([name, field]) => [name, field.get()]));
    const text = (name) => String(head[name]).trimEnd();
    if (control.no_open.get() !== 'X') { forms = 0; write('print request opened'); }
    forms += 1;
    const invoices = tables.it_invoice.array().map((row) => { const r = row.get(); return `${r.xblnr.get().trimEnd()} ${day(r.budat.get())} ${r.wrbtr.get().toFixed(2)}`; });
    write([text('belnr'), day(head.budat), text('kunnr').replace(/^0+/, ''), text('name1').padEnd(22), head.wrbtr.toFixed(2).padStart(8), head.waers.trimEnd(),
      `STCD3 [${text('stcd3')}]`.padEnd(21), `REASON [${text('reason')}]`.padEnd(59), `IT_INVOICE ${invoices.join(', ') || 'empty'}`].join(' '));
    const close = control.no_close.get() !== 'X';
    importing.job_output_info.get().outputdone.set(close ? 'X' : ' ');
    if (close) write(`print request closed, ${forms} form(s)`);
    abap.builtin.sy.get().subrc.set(0);
  },
};
