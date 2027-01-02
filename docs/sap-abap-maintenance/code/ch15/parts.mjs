// node build.mjs 15 lint && node ch15/parts.mjs
// What the syntax check says when only a part of the program arrives in the next system
import { cpSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { spawnSync } from 'node:child_process';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const code = dirname(dirname(fileURLToPath(import.meta.url)));
const inSystem = (from, file) => cpSync(join(code, from, file), join(code, 'build/15/parts/src', file));
const part = { main: 'zfir_ar_aging.prog.abap', top: 'zfir_ar_aging_top.prog.abap', t99: 'zfir_ar_aging_t99.prog.abap' };

const parts = {
  'request S4DK900301 without the include _T99': () => rmSync(join(code, 'build/15/parts/src', part.t99)),
  'only _F01 of S4DK900307, the rest as in chapter 7': () => {
    inSystem('ch07/src', part.main);
    inSystem('ch07/src', part.top);
    rmSync(join(code, 'build/15/parts/src', part.t99));
  },
};

for (const [name, change] of Object.entries(parts)) {
  const dir = join(code, 'build/15/parts');
  rmSync(dir, { recursive: true, force: true });
  cpSync(join(code, 'build/15/lint-3-headings'), dir, { recursive: true });
  change();
  const config = JSON.parse(readFileSync(join(dir, 'abaplint.json'), 'utf8'));
  config.rules.check_include = true;
  writeFileSync(join(dir, 'abaplint.json'), JSON.stringify(config));
  const { stdout } = spawnSync(join(code, 'node_modules/.bin/abaplint'), ['-f', 'json'], { cwd: dir, encoding: 'utf8', maxBuffer: 1e8 });
  const issues = JSON.parse(stdout.slice(stdout.indexOf('[')));
  console.log(`\n${name}: ${issues.length} error(s)`);
  for (const { file, start, description } of issues) {
    const line = readFileSync(file, 'utf8').split('\n')[start.row - 1].trim();
    console.log(`  ${file.split('/').pop()} line ${start.row}: ${description}   >> ${line}`);
  }
}
rmSync(join(code, 'build/15/parts'), { recursive: true, force: true });
