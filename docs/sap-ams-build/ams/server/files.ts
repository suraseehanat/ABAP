// Photos and documents. The file lies in a folder, the database keeps what it shows and who added it.
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';
import { AppError } from './http.ts';

const folder = () => process.env.AMS_FILES ?? join(import.meta.dirname, '../files');
const KINDS: Record<string, string> = { 'image/jpeg': 'jpg', 'image/png': 'png', 'application/pdf': 'pdf' };

export interface NewFile { itemId?: string | null; requestNo?: string | null; lineId?: string | null; kind: string; takenOn?: string | null; docNo?: string | null; docDate?: string | null }

export async function addFile(db: Db, f: NewFile, mime: string, data: Buffer, by: string): Promise<number> {
  const type = mime.split(';')[0], ending = KINDS[type];
  if (!ending || !Buffer.isBuffer(data) || !data.length) throw new AppError(415, 'bad_file');
  return db.tx(async t => {
    const row = await t.one(
      `insert into ams_file (item_id, request_no, line_id, kind, taken_on, doc_no, doc_date, mime, path, added_by, added_at)
       values ($1, $2, $3, $4, $5, $6, $7, $8, '', $9, $10) returning file_id`,
      [f.itemId ?? null, f.requestNo ?? null, f.lineId ?? null, f.kind, f.takenOn ?? today(), f.docNo ?? null, f.docDate ?? null, type, by, now().toISOString()]);
    const path = `${row!.file_id}.${ending}`;
    await mkdir(folder(), { recursive: true });
    await writeFile(join(folder(), path), data);      // a file that cannot be written takes its row back with it
    await t.q('update ams_file set path = $2 where file_id = $1', [row!.file_id, path]);
    return row!.file_id;
  });
}
export const readStored = (path: string) => readFile(join(folder(), path));
