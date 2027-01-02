// node ch08/compare.mjs     is the list of every version, line by line, the list of 1-before? Run node build.mjs 08 first.
import { spawnSync } from 'node:child_process';
import { dirname } from 'node:path';
import { cases } from './case.mjs';

const code = dirname(import.meta.dirname);
const run = (name, variant) => {
  const { stdout, stderr, status } = spawnSync(process.execPath, ['run.mjs', '08', name, variant], { cwd: code, encoding: 'utf8' });
  if (status || stderr) throw new Error(`${name} ${variant}: ${stderr || stdout}`);
  const [list, sql = ''] = stdout.split(/SQL: /);
  return { lines: list.trimEnd().split('\n'), selects: parseInt(sql, 10) };
};

for (const name of ['list', 'grow300', 'grow0', 'twice']) {
  const [first, ...others] = cases[name].variants;
  const old = run(name, first);
  console.log(`${name}: ${first} has ${old.lines.length - 2} lines and a total${old.selects ? `, ${old.selects} SELECTs` : ''}`);
  for (const variant of others) {
    const now = run(name, variant);
    const count = Math.max(old.lines.length, now.lines.length);
    const different = Array.from({ length: count }, (_, i) => i).filter((i) => old.lines[i] !== now.lines[i]);
    console.log(`  ${variant}: ${different.length ? `${different.length} of ${count - 1} DIFFERENT` : `all ${count - 1} the same`}${now.selects ? `, ${now.selects} SELECTs` : ''}`);
    for (const i of different) console.log(`    - ${old.lines[i]}\n    + ${now.lines[i]}`);
  }
}
