// Photos and documents. The file lies in a folder, the database keeps what it shows and who added it.
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';
import { need } from './http.ts';

const folder = () => process.env.AMS_FILES ?? join(import.meta.dirname, '../files');
/** What AMS takes. The sender only claims a type, the first bytes show whether it is true. */
const KINDS = new Map([
  ['image/jpeg', { ending: 'jpg', start: 'ffd8ff' }],
  ['image/png', { ending: 'png', start: '89504e47' }],
  ['application/pdf', { ending: 'pdf', start: '25504446' }],                // %PDF
]);

export interface NewFile {
  // what it belongs to
  itemId?: string | null; requestNo?: string | null; lineId?: string | null;
  kind: string; docNo?: string | null; docDate?: string | null;
}
export async function addFile(db: Db, f: NewFile, mime: string, data: Buffer, by: string): Promise<number> {
  const type = mime.split(';')[0], kind = KINDS.get(type)!;
  need(kind && Buffer.isBuffer(data) && data.toString('hex', 0, 4).startsWith(kind.start), 415, 'bad_file');
  return db.tx(async t => {
    const { file_id: id } = (await t.one(
      `insert into ams_file (item_id, request_no, line_id, kind, doc_no, doc_date, mime, path, taken_on, added_by, added_at)
       values ($1, $2, $3, $4, $5, $6, $7, '', $8, $9, $10) returning file_id`,
      [f.itemId ?? null, f.requestNo ?? null, f.lineId ?? null, f.kind, f.docNo ?? null, f.docDate ?? null, type,
        today(), by, now().toISOString()]))!;
    const path = `${id}.${kind.ending}`;
    await mkdir(folder(), { recursive: true });
    // a file that cannot be written takes its row back with it
    await writeFile(join(folder(), path), data);
    await t.q('update ams_file set path = $2 where file_id = $1', [id, path]);
    return id;
  });
}
export const readStored = (path: string) => readFile(join(folder(), path));
