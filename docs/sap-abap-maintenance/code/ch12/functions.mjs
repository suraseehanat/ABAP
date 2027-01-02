// What SAP does outside the program of chapter 12, in JavaScript: everything of chapter 11, and
//   the file system of the application server   ch12/files, in memory, with the folders in and done
//   OPEN DATASET, READ DATASET                 the additions that the runtime refuses, as the keyword documentation describes them:
//                                              SKIPPING BYTE-ORDER MARK, WITH SMART LINEFEED, and CX_SY_CONVERSION_CODEPAGE for bytes that are not UTF-8
//   MESSAGE                                    the job log. Type E or A writes 00 564 and ends the job
//   FILE_GET_NAME, DATE_CHECK_PLAUSIBILITY, ENQUEUE_EZSDT_FILE_LOG
//   ZSIM_RUN_JOBS                              runs the jobs of the case: [{ date, time, user, inputs, prepare(world) }]
import { readdirSync, readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { functions as ch11 } from '../ch11/functions.mjs';

const { MemoryDataset } = createRequire(import.meta.url)('@abaplint/runtime');
const text = (field) => String(field?.get?.() ?? field ?? '').trimEnd();
const raise = (name) => { throw Object.assign(new Error(`exception ${name}`), { classic: name }); };
const db = () => abap.context.databaseConnections.DEFAULT;
const rows = async (sql) => (await db().select({ select: sql })).rows;
const print = (line) => abap.statements.write(new abap.types.String().set(line), { newLine: true });
const system = globalThis.$case.system ?? 'S4P';
const folder = (name) => `/interface/${system}/orders/${name}/`;

// --- the application server
const files = {};
for (const name of readdirSync(new URL('./files', import.meta.url))) files[name] = new Uint8Array(readFileSync(new URL(`./files/${name}`, import.meta.url)));
const disk = {};
abap.context.dataset = new MemoryDataset(disk);

const statements = Object.getPrototypeOf(abap.statements);
const open = {};
abap.statements.openDataset = async function openDataset(name, options) {
  const wanted = options.unsupported ?? [];
  await statements.openDataset.call(this, name, { ...options, unsupported: wanted.filter((u) => !['SKIPPING BYTE-ORDER MARK', 'WITH SMART LINEFEED'].includes(u)) });
  open[text(name)] = { smart: wanted.includes('WITH SMART LINEFEED') };
  const file = abap.context.datasets[text(name)];
  const data = disk[text(name)];
  if (file && wanted.includes('SKIPPING BYTE-ORDER MARK') && data[0] === 0xEF && data[1] === 0xBB && data[2] === 0xBF) file.position = 3;
};
abap.statements.readDataset = async function readDataset(name, target, options) {
  const file = abap.context.datasets[text(name)];
  await statements.readDataset.call(this, name, target, options);
  if (!file || file.binary || abap.builtin.sy.get().subrc.get() !== 0) return;
  const line = target.get();
  if (line.includes('\uFFFD')) throw await new abap.Classes.CX_SY_CONVERSION_CODEPAGE().constructor_();
  if (open[text(name)]?.smart && line.endsWith('\r')) target.set(line.slice(0, -1));
};

// --- the job log
class JobCancelled extends Error {}
let job;
abap.statements.message = async function message(options) {
  if (options.into || !job) return statements.message.call(this, options);
  const type = text(options.type).toUpperCase();
  const words = typeof options.exceptionOrText?.get?.() === 'string' ? options.exceptionOrText.get() : undefined;
  if (words === undefined) throw new Error('the job log of the simulation takes MESSAGE text TYPE type only');
  job.push([words, '00', '001', type]);
  if (type !== 'E' && type !== 'A') return words;
  job.push(['Job cancelled after system exception ERROR_MESSAGE', '00', '564', 'A']);
  throw new JobCancelled();
};

// --- function modules
export const functions = { ...ch11,
  async FILE_GET_NAME({ exporting, importing }) {
    const name = { ZSD_ORDER_IN: 'in', ZSD_ORDER_DONE: 'done' }[text(exporting.logical_filename)];
    if (!name) raise('FILE_NOT_FOUND');
    importing.file_name.set(`${folder(name)}bom_${text(exporting.parameter_1)}.csv`);
  },
  async DATE_CHECK_PLAUSIBILITY({ exporting }) {
    const [, y, m, d] = text(exporting.date).match(/^(\d{4})(\d\d)(\d\d)$/) ?? raise('PLAUSIBILITY_CHECK_FAILED');
    const date = new Date(Date.UTC(y, m - 1, d));
    if (date.getUTCMonth() !== m - 1 || date.getUTCDate() !== Number(d)) raise('PLAUSIBILITY_CHECK_FAILED');
  },
  async ENQUEUE_EZSDT_FILE_LOG() {
    if (!world.lockedBy) return;
    abap.builtin.sy.get().msgv1.set(world.lockedBy);
    raise('FOREIGN_LOCK');
  },
};

// --- one night after the other
const world = {
  put: (date, as = date) => { disk[`${folder('in')}bom_${as}.csv`] = files[`bom_${date}.csv`]; },
  // the same file as a Thai code page (TIS-620) would write it
  putThai: (date) => { disk[`${folder('in')}bom_${date}.csv`] = Uint8Array.from(new TextDecoder().decode(files[`bom_${date}.csv`]), (c) => (c >= '\u0E01' ? c.charCodeAt(0) - 0x0E00 + 0xA0 : c.charCodeAt(0))); },
  sell: (matnr) => db().execute(`INSERT INTO mvke (mandt, matnr, vkorg, vtweg) VALUES ('100', '${matnr}', '1000', '10')`),
  sql: (command) => db().execute(command),
};

functions.ZSIM_RUN_JOBS = async () => {
  const version = process.argv[4];
  const sy = abap.builtin.sy.get();
  for (const [n, run] of globalThis.$case.jobs.entries()) {
    await run.prepare?.(world);
    sy.datum.set(run.date);
    sy.uzeit.set(run.time);
    sy.uname.set(run.user ?? 'BATCHUSER');
    sy.batch.set('X');
    job = [];
    abap.context.datasets = {};
    const program = await import(`../build/12/${version}/output/project/zsdi_order_file.prog.mjs?run=${n}`);
    await program.zsim_defaults?.({});
    for (const [name, value] of Object.entries(run.inputs)) program.$screen[name].set(value);
    print(`--- job ${n + 1}: ${run.date} ${run.time} ${text(sy.uname)}, file of ${run.inputs.p_date}`);
    let status = 'Finished';
    try { await program.$main(); } catch (error) {
      if (error instanceof JobCancelled) status = 'Canceled';
      else if (error.constructor?.INTERNAL_NAME) status = `Canceled, runtime error, ${error.constructor.INTERNAL_NAME}`;
      else throw error;
    }
    for (const [words, id, number, type] of job) print(`    ${type} ${id} ${number}  ${words}`);
    print(`    status ${status}`);
    await db().execute(`UPDATE vbak SET erzet = '${run.time}' WHERE erzet IS NULL`);
    job = undefined;
  }
  print('--- orders');
  for (const o of await rows('SELECT vbeln, bstnk, vdatu, erdat, erzet, ernam FROM vbak ORDER BY bstnk, vbeln')) {
    print(`    ${text(o.bstnk)}  ${Number(o.vbeln)}  ${o.vdatu}  ${o.erdat} ${o.erzet} ${text(o.ernam)}`);
  }
  print('--- ZSDT_FILE_LOG');
  for (const l of await rows('SELECT * FROM zsdt_file_log ORDER BY bstkd')) {
    print(`    ${text(l.bstkd)}  ${l.hash.slice(0, 8)}  ${Number(l.vbeln)}  ${text(l.filename)}  ${l.erdat} ${l.erzet} ${text(l.ernam)}`);
  }
  print('--- files');
  for (const [name, data] of Object.entries(disk)) print(`    ${name}  ${data.length} bytes`);
};
