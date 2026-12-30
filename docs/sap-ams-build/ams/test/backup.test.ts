// ops/backup.sh and ops/restore.sh, with small stand-ins for the programs of PostgreSQL: they write down what they
// were asked. Whether a backup really comes back is tried by hand (chapter 20), because that needs an empty server.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { test } from 'node:test';

const only = { skip: process.platform !== 'linux' && 'the server of AMS is a Linux' };
const OPS = join(import.meta.dirname, '../ops');
const URL = 'postgres://ams_owner:secret@db.example.com/ams?sslmode=require';

/** A computer of its own: a folder for the photos, one for the backups, and programs that only take notes. */
function computer(files: number, tools: Record<string, string> = {}) {
  const at = mkdtempSync(join(tmpdir(), 'ams-backup-')), bin = join(at, 'bin'), log = join(at, 'log');
  mkdirSync(bin);
  const note = `echo "$(basename "$0") $* [$PGPASSWORD]" >> ${log}\n`;
  const programs = {
    pg_dump: `${note}for a; do case "$a" in --file=*) echo dump > "\${a#--file=}";; esac; done`,
    pg_restore: note, psql: `${note}echo ${files}`, ...tools,
  };
  for (const [name, script] of Object.entries(programs)) {
    writeFileSync(join(bin, name), `#!/bin/sh\n${script}\n`);
    chmodSync(join(bin, name), 0o755);
  }
  const photos = join(at, 'files'), backups = join(at, 'backups');
  const run = (script: string, args: string[] = [], url = URL) => spawnSync(join(OPS, script), args, {
    encoding: 'utf8', env: { PATH: `${bin}:${process.env.PATH}`, DATABASE_URL: url, AMS_FILES: photos, BACKUPS: backups },
  });
  return { photos, backups, run, asked: () => readFileSync(log, 'utf8') };
}

test('the first night there is no photo yet, and the backup is complete all the same', only, () => {
  const c = computer(0), r = c.run('backup.sh');
  assert.equal(r.status, 0, r.stderr);
  assert.deepEqual(readdirSync(r.stdout.trim()).sort(), ['ams.dump', 'files.tar', 'sums']);
});
test('no folder although AMS has photos: the setting is wrong, and nobody shall find out on the day of the restore', only, () => {
  const c = computer(24), r = c.run('backup.sh');
  assert.equal(r.status, 1);
  assert.match(r.stderr, /24 files.*AMS_FILES/s);
  assert.equal(existsSync(c.photos), false);
});
test('a photo that arrives while tar is reading is no failure, everything else is', only, () => {
  const tar = (code: number) => `/usr/bin/env -i PATH=/usr/local/bin:/usr/bin:/bin tar "$@"; exit ${code}`;
  const grew = computer(1, { tar: tar(1) }), broke = computer(1, { tar: tar(2) });
  for (const c of [grew, broke]) { mkdirSync(c.photos); writeFileSync(join(c.photos, '1.jpg'), 'x'); }
  assert.equal(grew.run('backup.sh').status, 0);
  assert.notEqual(broke.run('backup.sh').status, 0);
  assert.match(readdirSync(broke.backups)[0], /\.part$/, 'nobody takes it for a complete one');
});
test('the password never stands on a command line, where everybody on the computer could read it', only, () => {
  const c = computer(0);
  const backup = c.run('backup.sh').stdout.trim();
  assert.equal(c.run('restore.sh', [backup]).status, 0);
  const asked = c.asked().trim().split('\n');
  assert.deepEqual(new Set(asked.map(a => a.split(' ')[0])), new Set(['psql', 'pg_dump', 'pg_restore']));
  for (const a of asked) {
    assert.match(a, /postgres:\/\/ams_owner@db\.example\.com\/ams\?sslmode=require/);
    assert.match(a, /^[^[]*\[secret\]$/, 'it goes through the environment instead');
    assert.doesNotMatch(a.split('[')[0], /secret/);
  }
});
test('an address without a password stays as it is, one with a coded password is sent back', only, () => {
  for (const url of ['postgres://ams_owner@db.example.com:5433/ams', 'postgres://db.example.com:5433/ams', 'postgres:///ams']) {
    const c = computer(0);
    assert.equal(c.run('backup.sh', [], url).status, 0, url);
    assert.ok(c.asked().split('\n')[0].includes(url), url);
  }
  const c = computer(0), r = c.run('backup.sh', [], 'postgres://ams_owner:se%40cret@db.example.com/ams');
  assert.equal(r.status, 1);
  assert.match(r.stderr, /PGPASSFILE/);
});
