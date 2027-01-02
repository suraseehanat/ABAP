// node build.mjs 04        puts every version of the programs of chapter 4 in build/04/, transpiled to JavaScript
// node build.mjs 04 lint   syntax check of ch04/src as the ABAP of release 7.50, selection screen included
// node build.mjs all       every chapter,   node build.mjs all lint   the same for the syntax check
import { cpSync, existsSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { classXml, headerLines, interfaceXml, programXml, tableXml, typePoolXml, forSimulation } from './abap.mjs';
import { tables as shared } from './tables.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const run = promisify(execFile);
const core = { url: 'https://github.com/open-abap/open-abap-core', ref: '7c94164c5ec4071805ce72a74661bb22eb37e853' };
const [, , which, mode] = process.argv;
const chapters = which === 'all' ? readdirSync(here).filter((d) => /^ch\d\d$/.test(d)).map((d) => d.slice(2)) : [which];
if (!which || !existsSync(join(here, `ch${chapters[0]}`))) throw new Error('usage: node build.mjs NN|all [lint]');

const load = async (path) => (existsSync(path) ? import(path) : {});

async function collect(chapter, name, { overlay = [], change = {}, leaveOut = [] }, screen) {
  const from = join(here, `ch${chapter}`);
  const dir = join(here, 'build', chapter, name);
  const src = join(dir, 'src');
  rmSync(dir, { recursive: true, force: true });
  mkdirSync(src, { recursive: true });
  for (const folder of [join(here, 'sim'), join(from, 'sim'), join(from, 'src'), ...overlay.map((o) => join(from, o))]) {
    if (existsSync(folder)) cpSync(folder, src, { recursive: true });
  }
  const read = (file) => readFileSync(join(src, file), 'utf8');
  const write = (file, text) => writeFileSync(join(src, file), text);
  for (const file of leaveOut) rmSync(join(src, file));
  for (const [file, edit] of Object.entries(change)) {
    const before = existsSync(join(src, file)) ? read(file) : '';
    const after = edit(before);
    if (after === before) throw new Error(`${name}: the change of ${file} changes nothing`);
    write(file, after);
  }
  const { tables: own = {} } = await load(join(from, 'tables.mjs'));
  for (const [table, definition] of Object.entries({ ...shared, ...own })) write(`${table.toLowerCase()}.tabl.xml`, tableXml(table, definition));

  const files = readdirSync(src);
  const headers = headerLines(files.filter((f) => f.endsWith('.prog.abap')).map(read));
  for (const file of files) {
    const base = file.split('.')[0];
    if (file.endsWith('.clas.abap') && !files.includes(`${base}.clas.xml`)) write(`${base}.clas.xml`, classXml(base));
    if (file.endsWith('.intf.abap') && !files.includes(`${base}.intf.xml`)) write(`${base}.intf.xml`, interfaceXml(base));
    if (file.endsWith('.type.abap')) write(`${base}.type.xml`, typePoolXml(base));
    if (!file.endsWith('.prog.abap')) continue;
    const isMain = /^\s*(REPORT|PROGRAM)\b/im.test(read(file));
    write(`${base}.prog.xml`, programXml(base, !isMain));
    if (!screen) {
      const plain = forSimulation(read(file), headers);
      write(file, plain.source);
      if (plain.names.length) writeFileSync(join(dir, `${base}.screen.json`), JSON.stringify(plain.names));
    }
  }
  return dir;
}

async function transpile(chapter, name, options) {
  const dir = await collect(chapter, name, options, false);
  writeFileSync(join(dir, 'transpile.json'), JSON.stringify({
    input_folder: ['src'], output_folder: 'output', libs: [core], write_unit_tests: false, write_source_map: false,
    options: { ignoreSyntaxCheck: false, addFilenames: true, addCommonJS: true, unknownTypes: 'runtimeError',
      setup: { filename: '../../../../setup.mjs', preFunction: 'setup' } },
  }));
  await run(join(here, 'node_modules/.bin/abap_transpile'), ['transpile.json'], { cwd: dir, maxBuffer: 1e8 })
    .catch((e) => { throw new Error(`ch${chapter} ${name}: ${e.stdout}${e.stderr}`); });

  // run.mjs fills the input fields of the selection screen: make them visible outside the module
  const screens = Object.fromEntries(readdirSync(dir).filter((f) => f.endsWith('.screen.json'))
    .map((f) => [f.replace('.screen.json', ''), JSON.parse(readFileSync(join(dir, f), 'utf8'))]));
  for (const file of readdirSync(join(dir, 'output/project')).filter((f) => f.endsWith('.prog.mjs'))) {
    const path = join(dir, 'output/project', file);
    const text = readFileSync(path, 'utf8');
    const used = Object.entries(screens).filter(([base, s]) => file === `${base}.prog.mjs` || s.every((n) => new RegExp(`^let ${n} = `, 'm').test(text)));
    const names = [...new Set(used.flatMap(([, s]) => s))];
    const unsupported = text.match(/throw new Error\("([^"]*(?:not supported|todo)[^"]*)"\)/);
    if (unsupported) console.log(`  warning, ch${chapter} ${name} ${file}: ${unsupported[1]}`);
    if (names.length) writeFileSync(path, `${text}\nexport const $screen = { ${names.join(', ')} };\n`);
  }
  console.log(`ch${chapter} ${name}: built`);
}

async function lint(chapter, name, options) {
  const dir = await collect(chapter, `lint-${name}`, options, true);
  writeFileSync(join(dir, 'abaplint.json'), JSON.stringify({
    global: { files: '/src/**/*.*' },
    dependencies: [{ url: core.url, folder: '/deps', files: '/src/**/*.*' }],
    syntax: { version: 'v750', errorNamespace: '^(Z|Y|LCL_|LTC_|LTD_|CL_SALV|CX_SALV)' },
    rules: { parser_error: true, check_syntax: true, unknown_types: true, line_length: { length: 100 } },
  }));
  const { stdout } = await run(join(here, 'node_modules/.bin/abaplint'), [], { cwd: dir, maxBuffer: 1e8 }).catch((e) => { process.exitCode = 1; return e; });
  console.log(`ch${chapter} ${name}: ${stdout.trim()}`);
}

for (const chapter of chapters) {
  const { variants = { fixed: {} } } = await import(`./ch${chapter}/case.mjs`);
  const work = Object.entries(variants).filter(([, v]) => mode !== 'lint' || v.lint !== false).map(([name, options]) => (mode === 'lint' ? lint : transpile)(chapter, name, options));
  await Promise.all(work);
}
