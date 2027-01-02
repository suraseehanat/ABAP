// node build.mjs        puts the three versions of the program in build/, each transpiled to JavaScript
// node build.mjs lint   syntax check of src/ as the ABAP of release 7.50
// The transpiler cannot run a selection screen, so sim/zsim_credit_memo.prog.abap stands in for the main program and
// for _sel. The includes _top, _f01 and _t99 run as they are.
import { cpSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const run = promisify(execFile);
const core = { url: 'https://github.com/open-abap/open-abap-core', ref: '7c94164c5ec4071805ce72a74661bb22eb37e853' };
const MAIN = ['zfir_credit_memo.prog.abap', 'zfir_credit_memo_sel.prog.abap'];   // not in the simulation

const NO_TESTS = { 'zfir_credit_memo_t99.prog.abap': () => '* no tests yet\n' };
// What the debugger shows at READ TABLE, written out: node run.mjs trace
const TRACE = {
  'zfir_credit_memo_f01.prog.abap': (source) => source.replace('    IF sy-subrc = 0.\n      gs_output-inv_xblnr', `\
    WRITE / |memo { gs_memo-belnr }/{ gs_memo-gjahr } refers to { gs_memo-rebzg }/{ gs_memo-rebzj }: sy-subrc { sy-subrc } sy-tabix { sy-tabix }|.
$&`).replace('  LOOP AT gt_memo INTO gs_memo.', `\
  LOOP AT gt_invoice INTO gs_invoice.
    WRITE / |GT_INVOICE[{ sy-tabix }] { gs_invoice-kunnr } { gs_invoice-belnr } { gs_invoice-gjahr } { gs_invoice-xblnr }|.
  ENDLOOP.
$&`),
};

function collect(name, { f01, leaveOut = [], change = {} }) {
  const dir = join(here, 'build', name);
  rmSync(dir, { recursive: true, force: true });
  mkdirSync(join(dir, 'src'), { recursive: true });
  const put = (folder) => cpSync(join(here, folder), join(dir, 'src'), { recursive: true });
  for (const folder of ['sim', 'src', ...(f01 ? [f01] : [])]) put(folder);
  for (const file of leaveOut) rmSync(join(dir, 'src', file));
  for (const [file, edit] of Object.entries(change)) {
    writeFileSync(join(dir, 'src', file), edit(readFileSync(join(dir, 'src', file), 'utf8')));
  }
  for (const file of readdirSync(join(dir, 'src')).filter((f) => f.endsWith('.prog.abap'))) {
    const program = file.replace('.prog.abap', '');
    const kind = /_(top|sel|f01|t99)$/.test(program) ? 'I' : '1';
    writeFileSync(join(dir, 'src', `${program}.prog.xml`), `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_PROG" serializer_version="v1.0.0"><asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0"><asx:values><PROGDIR><NAME>${program.toUpperCase()}</NAME><SUBC>${kind}</SUBC><RLOAD>E</RLOAD></PROGDIR></asx:values></asx:abap></abapGit>
`);
  }
  return dir;
}

async function transpile(name, options) {
  const dir = collect(name, { ...options, leaveOut: MAIN });
  writeFileSync(join(dir, 'transpile.json'), JSON.stringify({
    input_folder: ['src'], output_folder: 'output', libs: [core], write_unit_tests: false, write_source_map: false,
    options: { ignoreSyntaxCheck: false, addFilenames: true, addCommonJS: true, unknownTypes: 'runtimeError',
      setup: { filename: '../../../setup.mjs', preFunction: 'setup' } },
  }));
  await run(join(here, 'node_modules/.bin/abap_transpile'), ['transpile.json'], { cwd: dir });
  console.log(`${name}: built`);
}

if (process.argv[2] === 'lint') {
  const dir = collect('lint', {});
  writeFileSync(join(dir, 'abaplint.json'), JSON.stringify({
    global: { files: '/src/**/*.*' },
    dependencies: [{ url: core.url, folder: '/deps', files: '/src/**/*.*' }],
    syntax: { version: 'v750', errorNamespace: '^(Z|Y|LCL_|LTC_|BSI|BSA|KNA1|CL_SALV|CX_SALV)' },
    rules: { parser_error: true, check_syntax: true, unknown_types: true, line_length: { length: 100 } },
  }));
  const { stdout } = await run(join(here, 'node_modules/.bin/abaplint'), [], { cwd: dir })
    .catch((e) => { process.exitCode = 1; return e; });
  console.log(stdout);
} else {
  await Promise.all([
    transpile('1-before', { f01: 'steps/1-before', change: NO_TESTS }),
    transpile('trace', { f01: 'steps/1-before', change: { ...NO_TESTS, ...TRACE } }),
    transpile('2-moved', { f01: 'steps/2-moved' }),
    transpile('3-fixed', {}),
  ]);
}
