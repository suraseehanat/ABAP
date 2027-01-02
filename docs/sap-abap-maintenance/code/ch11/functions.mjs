// What SAP does outside the programs of chapter 11, in JavaScript.
//   GUI_UPLOAD                       reads ch11/files/<name of the file>
//   CONVERT_DATE_TO_EXTERNAL         writes a date in the format of the user (USR01-DATFM of SY-UNAME)
//   CONVERT_DATE_TO_INTERNAL         reads what stands in a date field the way the screen of that user reads it
//   ZSIM_SCREEN_QUANTITY             the same for a quantity field (USR01-DCPFM). Not a function module of SAP.
//   BAPI_SALESORDER_CREATEFROMDAT2   creates sales orders, from $case.firstOrder on (15101 when the case has none)
//   BAPI_TRANSACTION_COMMIT          writes what the BAPI has collected, BAPI_TRANSACTION_ROLLBACK forgets it
// Chapter 12 can use all of it: export { functions } from '../ch11/functions.mjs', with ch11/tables.mjs.
import { existsSync, readFileSync } from 'node:fs';
import { columns, INITIAL } from '../abap.mjs';
import { tables as shared } from '../tables.mjs';

const MANDT = '100';
const db = () => abap.context.databaseConnections.DEFAULT;
const rows = async (sql) => (await db().select({ select: sql })).rows;
const text = (field) => String(field?.get?.() ?? '').trimEnd();
const raise = (name) => { throw Object.assign(new Error(`exception ${name}`), { classic: name }); };

const settings = async () => {
  const user = text(abap.builtin.sy.get().uname);
  const [found] = await rows(`SELECT datfm, dcpfm FROM usr01 WHERE bname = '${user}'`);
  if (!found) throw new Error(`no user ${user} in USR01 of the sample data`);
  return { datfm: String(found.datfm).trim() || '1', dcpfm: String(found.dcpfm).trim() };
};
const DATE = { 1: ['DMY', '.'], 2: ['MDY', '/'], 3: ['MDY', '-'], 4: ['YMD', '.'], 5: ['YMD', '/'], 6: ['YMD', '-'] };

export const functions = {
  async GUI_UPLOAD({ exporting, tables }) {
    const name = text(exporting.filename).split(/[\\/]/).pop();
    const file = new URL(`./files/${name}`, import.meta.url);
    if (!existsSync(file)) throw new Error(`no file ${name} in ch11/files`);
    for (const line of readFileSync(file, 'utf8').replace(/\r/g, '').replace(/\n$/, '').split('\n')) {
      abap.statements.append({ source: new abap.types.String().set(line), target: tables.data_tab });
    }
  },

  async CONVERT_DATE_TO_EXTERNAL({ exporting, importing }) {
    const d = text(exporting.date_internal);
    const [order, separator] = DATE[(await settings()).datfm];
    const part = { Y: d.slice(0, 4), M: d.slice(4, 6), D: d.slice(6) };
    importing.date_external.set([...order].map((p) => part[p]).join(separator));
  },

  async CONVERT_DATE_TO_INTERNAL({ exporting, importing }) {
    const [order] = DATE[(await settings()).datfm];
    const digits = text(exporting.date_external).replace(/\D/g, '');
    const part = {};
    let at = 0;
    for (const p of order) { const n = p === 'Y' ? 4 : 2; part[p] = digits.slice(at, at + n); at += n; }
    const date = new Date(Date.UTC(part.Y, part.M - 1, part.D));
    const valid = digits.length === 8 && date.getUTCMonth() === part.M - 1 && date.getUTCDate() === Number(part.D);
    if (!valid) raise('DATE_EXTERNAL_IS_INVALID');
    importing.date_internal.set(`${part.Y}${part.M}${part.D}`);
  },

  async ZSIM_SCREEN_QUANTITY({ exporting, importing }) {
    const typed = text(exporting.input);
    const { dcpfm } = await settings();
    const plain = dcpfm === 'X' ? typed.replaceAll(',', '') : typed.replaceAll(dcpfm === 'Y' ? ' ' : '.', '').replace(',', '.');
    importing.output.set(Number(plain));
  },
};

// The sales order BAPI. It checks what the sample data can answer: order type, sold-to party, material.
let waiting = [];
let last;
const T100 = {
  'V1 311': ['S', '&1 &2 has been saved'],
  'V1 312': ['E', 'Sales document type &1 is not defined'],
  'V1 382': ['E', 'Material &1 is not defined for sales org.&2, distr.chan.&3, language &4'],
  'V4 219': ['E', 'Sales document &1 was not changed'],
  'V4 233': ['S', '&1 has been processed successfully'],
  'V4 248': ['E', 'Error in &1 &2'],
  'VP 197': ['E', 'Sold-to party &1 not maintained for sales area &2 &3 &4'],
};

functions.BAPI_SALESORDER_CREATEFROMDAT2 = async ({ exporting, importing, tables }) => {
  const list = (name) => (tables[name]?.array() ?? []).map((row) => row.get());
  const messages = [];
  const say = (code, ...values) => {
    const [type, pattern] = T100[code];
    const [id, number] = code.split(' ');
    messages.push({ type, id, number, message: pattern.replace(/ ?&(\d)/g, (m, n) => (values[n - 1] ? `${m.startsWith(' ') ? ' ' : ''}${values[n - 1]}` : '')),
      ...Object.fromEntries(values.map((v, i) => [`message_v${i + 1}`, v])) });
  };
  const head = exporting.order_header_in.get();
  const area = [text(head.sales_org), text(head.distr_chan), text(head.division)];
  const soldTo = list('order_partners').find((p) => text(p.partn_role) === 'AG');
  const customer = text(soldTo?.partn_numb);

  let good = true;
  if (text(head.doc_type) !== 'TA') { say('V1 312', text(head.doc_type)); good = false; }
  if (!(await rows(`SELECT kunnr FROM kna1 WHERE kunnr = '${customer}'`)).length) { say('VP 197', customer, ...area); good = false; }
  if (good) say('V4 233', 'SALES_HEADER_IN');
  const items = list('order_items_in').map((i) => ({ posnr: text(i.itm_number), matnr: text(i.material) }));
  for (const item of items) {
    if ((await rows(`SELECT matnr FROM mvke WHERE matnr = '${item.matnr}' AND vkorg = '${area[0]}' AND vtweg = '${area[1]}'`)).length) continue;
    say('V1 382', item.matnr, area[0], area[1], 'EN');
    say('V4 248', 'SALES_ITEM_IN', item.posnr);
    good = false;
  }
  if (good) say('V4 233', 'SALES_ITEM_IN');
  if (!good) say('V4 219', '');

  if (good && text(exporting.testrun) !== 'X') {
    const first = Number(globalThis.$case.firstOrder ?? 15101);
    const [{ top }] = await rows('SELECT MAX(vbeln) AS top FROM vbak');
    last = Math.max(last ?? 0, first - 1, Number(top ?? 0)) + 1;
    const vbeln = String(last).padStart(10, '0');
    const sched = list('order_schedules_in');
    waiting.push(['VBAK', { vbeln, erdat: text(abap.builtin.sy.get().datum), ernam: text(abap.builtin.sy.get().uname), vbtyp: 'C', auart: 'TA', vkorg: area[0], vtweg: area[1], spart: area[2],
      vdatu: text(head.req_date_h), bstnk: text(head.purch_no_c), kunnr: customer }]);
    for (const item of items) {
      const line = sched.find((s) => text(s.itm_number) === item.posnr);
      waiting.push(['VBAP', { vbeln, ...item, kwmeng: line?.req_qty.get() ?? 0, vrkme: 'PC', werks: '1000' }]);
      waiting.push(['VBEP', { vbeln, posnr: item.posnr, etenr: '0001', edatu: text(line?.req_date), wmeng: line?.req_qty.get() ?? 0, vrkme: 'PC' }]);
    }
    say('V1 311', 'Standard Order', String(last));
    importing?.salesdocument?.set(vbeln);
  }
  for (const m of messages) {
    const row = tables.return.getRowType().clone();
    for (const [name, value] of Object.entries(m)) row.get()[name].set(value);
    abap.statements.append({ source: row, target: tables.return });
  }
};

functions.BAPI_TRANSACTION_COMMIT = async () => {
  for (const [table, row] of waiting) await db().execute(insert(table, row));
  waiting = [];
};
functions.BAPI_TRANSACTION_ROLLBACK = async () => { waiting = []; };

function insert(table, row) {
  const fields = columns(shared[table]);
  const values = { MANDT, ...Object.fromEntries(Object.entries(row).map(([k, v]) => [k.toUpperCase(), v])) };
  const list = fields.map(({ name, kind, length }) => {
    const value = values[name] ?? INITIAL(kind, length);
    return typeof value === 'number' ? String(value) : `'${String(value).replaceAll("'", "''")}'`;
  });
  return `INSERT INTO '${table.toLowerCase()}' (${fields.map((f) => `'${f.name.toLowerCase()}'`).join(',')}) VALUES (${list.join(',')});`;
}
