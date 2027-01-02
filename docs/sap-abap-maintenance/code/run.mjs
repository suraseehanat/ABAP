// node run.mjs 04          the cases of chapter 4 that can be run (ch04/case.mjs)
// node run.mjs 04 list     runs one case in every version it names;   node run.mjs 04 all   every case
import { readFileSync, readdirSync } from 'node:fs';
import { spawnSync } from 'node:child_process';

const [, , chapter, wanted, version] = process.argv;
const { cases } = await import(`./ch${chapter}/case.mjs`);
if (!wanted) {
  for (const [name, c] of Object.entries(cases)) console.log(`${name.padEnd(12)} ${c.text ?? ''}  [${c.variants.join(', ')}]`);
  process.exit();
}
if (!version) {   // one process per version: each has its own ABAP runtime and database
  for (const name of wanted === 'all' ? Object.keys(cases) : [wanted]) {
    for (const each of cases[name].variants) {
      console.log(`\n== ${name}, ${each}`);
      const { status } = spawnSync(process.execPath, [import.meta.filename, chapter, name, each], { stdio: 'inherit' });
      if (status) process.exitCode = status;
    }
  }
  process.exit();
}

const chosen = cases[wanted];
globalThis.$case = { chapter, ...chosen };
const output = `./build/${chapter}/${version}/output`;
const { initializeABAP } = await import(`${output}/init.mjs`);
await initializeABAP();
const sy = abap.builtin.sy.get();
sy.mandt.set('100');
sy.datum.set(chosen.today ?? '20280114');
sy.uzeit.set(chosen.time ?? '090000');
sy.uname.set(chosen.user ?? 'DEVUSER01');
sy.langu.set('E');

if (chosen.tests) await runTests(chosen.tests === true ? undefined : chosen.tests);
else await runReport();

async function runReport() {
  const program = await import(`${output}/project/${chosen.program}.prog.mjs`);
  await program.zsim_defaults?.({});
  await program.zsim_initialization?.({});
  for (const [name, value] of Object.entries(chosen.inputs ?? {})) {
    const field = program.$screen?.[name];
    if (!field) throw new Error(`${chosen.program} has no input field ${name}`);
    if (!Array.isArray(value)) { field.set(value); continue; }
    for (const [sign, option, low, high = ''] of value) {
      const row = field.getHeader();
      for (const [part, text] of Object.entries({ sign, option, low, high })) row.get()[part].set(text);
      abap.statements.append({ source: row, target: field });
    }
  }
  const log = [];
  try {
    await program.zsim_at_selection_screen?.({});
    globalThis.$sql.length = 0;
    await program.$main();
  } catch (error) {
    log.push(`runtime error: ${error.constructor?.INTERNAL_NAME ?? error.constructor?.name ?? error} ${(await error.get_text?.())?.get?.() ?? error.message ?? ''}`);
  }
  const text = abap.Console?.get?.() ?? '';
  if (text) console.log(text);
  for (const line of log) console.log(line);
  if (chosen.sql) {
    const count = {};
    for (const statement of globalThis.$sql) {
      const tables = [...statement.matchAll(/(?:FROM|JOIN)\s+['"]?(\w+)['"]?/gi)].map((m) => m[1].toUpperCase()).join(' + ');
      count[tables] = (count[tables] ?? 0) + 1;
    }
    console.log(`SQL: ${globalThis.$sql.length} statements`);
    for (const [tables, n] of Object.entries(count)) console.log(`  ${String(n).padStart(6)}  ${tables}`);
  }
}

async function runTests(only) {
  const source = `./build/${chapter}/${version}/src`;
  const modules = readdirSync(new URL(`${output}/project`, import.meta.url)).filter((f) => f.endsWith('.mjs'));
  let failed = 0;
  for (const file of readdirSync(new URL(source, import.meta.url)).filter((f) => f.endsWith('.abap'))) {
    const text = readFileSync(new URL(`${source}/${file}`, import.meta.url), 'utf8');
    for (const [, name, body] of text.matchAll(/^\s*CLASS\s+(\w+)\s+DEFINITION([^.]*FOR\s+TESTING[\s\S]*?)^\s*ENDCLASS\./gim)) {
      if (only && only.toLowerCase() !== name.toLowerCase()) continue;
      const methods = [...body.replace(/^[^.]*\./, '').matchAll(/(\w+)\s+FOR\s+TESTING/gi)].map((m) => m[1].toLowerCase());
      if (!methods.length) continue;
      const holder = modules.find((m) => new RegExp(`^(?:export )?class ${name.toLowerCase()}\\b`, 'm').test(readFileSync(new URL(`${output}/project/${m}`, import.meta.url), 'utf8')));
      const localClass = (await import(`${output}/project/${holder}`))[name.toLowerCase()];
      await localClass.class_setup?.();
      for (const method of methods) {
        const inside = (await new localClass().constructor_()).FRIENDS_ACCESS_INSTANCE;
        try {
          await inside.setup?.();
          await inside[method]();
          console.log(`passed  ${method}`);
        } catch (error) {
          failed += 1;
          const reason = error.expected === undefined
            ? `raised ${error.constructor?.INTERNAL_NAME ?? error}: ${(await error.get_text?.())?.get?.() ?? ''}`
            : `expected [${error.expected.get()}] actual [${error.actual.get()}] ${error.msg?.get?.() ?? ''}`.trim();
          console.log(`FAILED  ${method}  ${reason}`);
        } finally {
          await inside.teardown?.();
        }
      }
      await localClass.class_teardown?.();
    }
  }
  if (failed) console.log(`${failed} failed`);
}
