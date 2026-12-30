// The photos and papers of one item, also those that came with a request or with a line of a count, and who may open them.
import type { ItemFile, User } from '../shared/types.ts';
import type { Db } from './db.ts';
import { readStored } from './files.ts';
import { AppError, need } from './http.ts';
import { findItems, maySee } from './items.ts';

export const WHOLE = 'รูปทั้งเครื่อง';

export const filesOf = (db: Db, itemId: string) => db.q<ItemFile>(
  `select file_id as "fileId", kind, taken_on as "takenOn", doc_no as "docNo", doc_date as "docDate", mime,
          coalesce(name, added_by) as "addedBy", added_at as "addedAt"
   from ams_file left join ams_user on user_id = added_by
   where item_id = $1 or request_no in (select request_no from ams_request_item where item_id = $1)
      or line_id in (select line_id from ams_count_line where item_id = $1) order by file_id desc`, [itemId]);

/** A file may be opened by whoever sees one of its items in full, and by those at the place where the goods go or were found. */
export async function fileFor(db: Db, user: User, id: string): Promise<{ mime: string; data: Buffer }> {
  const f = /^\d{1,15}$/.test(id) && await db.one('select * from ams_file where file_id = $1', [id]);
  if (!f) throw new AppError(404, 'item_no_file');
  const items = await findItems(db, `i.item_id = $1 or i.item_id in (select item_id from ams_request_item where request_no = $2)
    or i.item_id in (select item_id from ams_count_line where line_id = $3)`, [f.item_id, f.request_no, f.line_id]);
  const places = await db.q(
    `select to_plant as plant, to_location as location, to_holder as holder_no from ams_request where request_no = $1
     union all
     select plant, found_location, null from ams_count_line join ams_count_round using (round_no) where line_id = $2`,
    [f.request_no, f.line_id]);
  const wholeMachine = f.item_id && f.kind === WHOLE && f.mime.startsWith('image/');      // helps anybody to recognise it
  need(wholeMachine || [...items, ...places].some(r => maySee(r, user)), 403, 'item_hidden');
  const data = await readStored(f.path).catch(() => { throw new AppError(404, 'item_no_file'); });
  return { mime: f.mime, data };
}
