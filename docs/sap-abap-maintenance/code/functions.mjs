// Function modules of SAP that the sample programs call, in JavaScript. A chapter adds its own in chNN/functions.mjs.
// A function gets { exporting, importing, changing, tables, exceptions } with the names as the ABAP wrote them.
export const functions = {
  async CONVERSION_EXIT_ALPHA_INPUT({ exporting, importing }) {
    const text = exporting.input.get().trim();
    const length = importing.output.getLength?.() ?? 10;
    importing.output.set(/^\d+$/.test(text) ? text.padStart(length, '0') : text);
  },
  async CONVERSION_EXIT_ALPHA_OUTPUT({ exporting, importing }) {
    const text = exporting.input.get().trim();
    importing.output.set(/^\d+$/.test(text) ? text.replace(/^0+(?=\d)/, '') : text);
  },
};

// REUSE_ALV_GRID_DISPLAY writes the list as text: the columns of the field catalog, then the sums
functions.REUSE_ALV_GRID_DISPLAY = async ({ exporting, tables }) => {
  const text = (value) => {
    const raw = value.get();
    if (typeof raw === 'number') return String(Number(raw.toFixed(3)));
    const s = String(raw).trimEnd();
    if (/^\d{8}$/.test(s) && value.constructor.name === 'Date') return s === '00000000' ? '' : `${s.slice(6)}.${s.slice(4, 6)}.${s.slice(0, 4)}`;
    return /^0+\d+$/.test(s) ? s.replace(/^0+/, '') : s;
  };
  const columns = exporting.it_fieldcat.array().map((row) => {
    const r = row.get();
    const get = (name) => String(r[name]?.get?.() ?? '').trim();
    return { name: get('fieldname').toLowerCase(), head: get('seltext_l') || get('seltext_m') || get('seltext_s') || get('reptext_ddic') || get('fieldname'), sum: get('do_sum') === 'X', hidden: get('no_out') === 'X' || get('tech') === 'X' };
  }).filter((c) => !c.hidden);
  const lines = [columns.map((c) => c.head)];
  const sums = {};
  for (const row of tables.t_outtab.array()) {
    lines.push(columns.map((c) => {
      const field = row.get()[c.name];
      if (!field) throw new Error(`field catalog: ${c.name} is not in the output table`);
      if (c.sum) sums[c.name] = (sums[c.name] ?? 0) + Number(field.get());
      return text(field);
    }));
  }
  if (columns.some((c) => c.sum)) lines.push(columns.map((c) => (c.sum ? String(Number((sums[c.name] ?? 0).toFixed(3))) : '')));
  const width = columns.map((_, i) => Math.max(...lines.map((l) => l[i].length)));
  for (const line of lines) {
    const row = line.map((cell, i) => cell.padEnd(width[i])).join(' | ').trimEnd();
    abap.statements.write(new abap.types.String().set(row), { newLine: true });
  }
  abap.builtin.sy.get().subrc.set(0);
};
