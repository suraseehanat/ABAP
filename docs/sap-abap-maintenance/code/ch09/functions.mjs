// REUSE_ALV_GRID_DISPLAY as chapter 9 needs it, written as text: IT_SORT with subtotals, QFIELDNAME and CFIELDNAME,
// a saved layout ($case.layout) and clicks ($case.clicks) that call the FORM of I_CALLBACK_USER_COMMAND.
// What it imitates, from SAP Help: the table of the program itself is sorted, sorted columns show an equal value once,
// a total stands per unit, a layout brings its own columns and its own sort order.
abap.builtin.sy.get().repid ??= new abap.types.Character(40).set(globalThis.$case.program.toUpperCase());   // the runtime has no SY-REPID
const DECIMALS = { JPY: 0, PC: 0 };   // TCURX and T006 of the sample company; every other currency has two
const write = (text) => abap.statements.write(new abap.types.String().set(text.trimEnd()), { newLine: true });
const text = (field) => String(field?.get?.() ?? '').trim();

const amount = (value, decimals) => {
  const [whole, rest] = Math.abs(value).toFixed(decimals).split('.');
  return `${whole.replace(/\B(?=(\d{3})+$)/g, ',')}${rest ? `.${rest}` : ''}${value < 0 ? '-' : ''}`;
};
const show = (field, column, unit) => {
  const value = field.get();
  if (typeof value === 'number') {
    if (column.cfield) return amount(value * 100 / 10 ** (DECIMALS[unit] ?? 2), DECIMALS[unit] ?? 2);
    return amount(value, column.qfield ? DECIMALS[unit] ?? 3 : field.getDecimals?.() ?? 0);
  }
  const s = String(value).trimEnd();
  if (field.constructor.name === 'Date') return s === '00000000' ? '' : `${s.slice(6)}.${s.slice(4, 6)}.${s.slice(0, 4)}`;
  return s.replace(/^0+(?=\d+$)/, '');
};

export const functions = {
  async REUSE_ALV_GRID_DISPLAY({ exporting, tables }) {
    const { layout, clicks = [] } = globalThis.$case;
    const rows = (table) => (table?.array() ?? []).map((row) => Object.fromEntries(Object.entries(row.get()).map(([k, v]) => [k, text(v)])));
    let columns = rows(exporting.it_fieldcat).filter((c) => c.no_out !== 'X' && c.tech !== 'X').map((c) => ({
      name: c.fieldname.toLowerCase(), head: c.seltext_l || c.seltext_m || c.seltext_s || c.fieldname, sum: c.do_sum === 'X',
      unit: (c.cfieldname || c.qfieldname).toLowerCase(), cfield: c.cfieldname, qfield: c.qfieldname }));
    let sort = rows(exporting.it_sort).sort((a, b) => a.spos - b.spos).map((s) => ({ name: s.fieldname.toLowerCase(), down: s.down === 'X', subtotal: s.subtot === 'X' }));
    if (layout) {
      columns = layout.columns.map((name) => columns.find((c) => c.name === name.toLowerCase())).filter(Boolean);
      sort = layout.sort ?? [];
      write(`Layout ${layout.name}`);
    }

    const out = tables.t_outtab.array();
    const compare = (a, b) => { const [x, y] = [a.get(), b.get()]; return x < y ? -1 : x > y ? 1 : 0; };
    out.sort((a, b) => sort.reduce((r, s) => r || compare(a.get()[s.name], b.get()[s.name]) * (s.down ? -1 : 1), 0));

    const lines = [{ cells: columns.map((c) => c.head) }];
    const levels = [{ rows: [] }, ...sort.filter((s) => s.subtotal).map((s) => ({ name: s.name, upTo: sort.indexOf(s), rows: [] }))];
    const key = (row, upTo) => sort.slice(0, upTo + 1).map((s) => String(row.get()[s.name].get())).join('|');
    const total = (level) => {   // one line per unit
      const sums = {};
      for (const row of level.rows) {
        for (const c of columns.filter((x) => x.sum)) {
          const unit = c.unit ? text(row.get()[c.unit]) : '';
          ((sums[unit] ??= {})[c.name] ??= { value: 0, field: row.get()[c.name] }).value += row.get()[c.name].get();
        }
      }
      for (const [unit, sum] of Object.entries(sums)) {
        lines.push({ index: 0, cells: columns.map((c) => {
          if (c.name === level.name) return show(level.rows[0].get()[c.name], c);
          if (c.name === columns.find((x) => x.sum)?.unit) return unit;
          return sum[c.name] ? show({ get: () => sum[c.name].value, getDecimals: () => sum[c.name].field.getDecimals() }, c, unit) : '';
        }) });
      }
      level.rows = [];
    };
    for (const [i, row] of out.entries()) {
      const before = out[i - 1];
      for (const level of levels.slice(1).reverse()) if (before && key(before, level.upTo) !== key(row, level.upTo)) total(level);
      for (const level of levels) level.rows.push(row);
      lines.push({ index: i + 1, cells: columns.map((c) => {
        const field = row.get()[c.name];
        if (!field) throw new Error(`field catalog: ${c.name.toUpperCase()} is not in the output table`);
        const at = sort.findIndex((s) => s.name === c.name);
        return before && at >= 0 && key(before, at) === key(row, at) ? '' : show(field, c, c.unit && text(row.get()[c.unit]));
      }) });
    }
    if (columns.some((c) => c.sum)) for (const level of levels.reverse()) total(level);

    const width = columns.map((_, i) => Math.max(...lines.map((l) => l.cells[i].length)));
    const number = (c) => c.sum || c.unit || ['late'].includes(c.name);
    for (const { cells } of lines) write(cells.map((cell, i) => (number(columns[i]) ? cell.padStart(width[i]) : cell.padEnd(width[i]))).join(' | '));

    const back = text(exporting.i_callback_user_command);
    for (const { line, field } of clicks) {
      const at = lines[line];
      write(`click on ${field} in the line [${at.cells.filter(Boolean).slice(0, 3).join(' | ')}], TABINDEX ${at.index}`);
      const self = new abap.types.Structure({ tabname: new abap.types.Character(30), tabindex: new abap.types.Integer(), fieldname: new abap.types.Character(30), value: new abap.types.Character(60), refresh: new abap.types.Character(1) });
      self.get().tabname.set('GT_LIST');
      self.get().tabindex.set(at.index);
      self.get().fieldname.set(field);
      self.get().value.set(at.cells[columns.findIndex((c) => c.name === field.toLowerCase())]);
      const form = abap.Forms[`PROG-${text(exporting.i_callback_program)}-${back}`];
      if (form) await form({ r_ucomm: new abap.types.Character(70).set('&IC1'), rs_selfield: self });
    }
    abap.builtin.sy.get().subrc.set(0);
  },
};
