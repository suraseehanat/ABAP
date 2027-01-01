// Who follows a line, who may work on it, and who signs an area.
import type { CountFollow, User } from '../shared/types.ts';
import { has, leads, looksAfter } from './auth.ts';
import { today } from './clock.ts';
import type { Db } from './db.ts';
import { findItems } from './items.ts';

const peopleWith = (db: Db, role: string) => db.q(
  `select r.plant, r.location, r.cost_center, u.name from ams_user_role r join ams_user u using (user_id)
   where r.role = $1 and u.active and r.valid_from <= $2 and (r.valid_to is null or r.valid_to >= $2)
   order by u.user_id desc`, [role, today()]);

/** Name of the keeper by "plant location". */
export const keepersOf = async (db: Db): Promise<Map<string, string>> =>
  new Map((await peopleWith(db, 'ผู้ดูแลพื้นที่')).map(r => [`${r.plant} ${r.location}`, r.name]));

/** Who may work on a line: accounting, the keeper of the
 *  item, and the keeper of the place where it was found. */
export const mayFollow = (u: User, plant: string, { keeperOf, found }: Pick<CountFollow, 'keeperOf' | 'found'>): boolean =>
  has(u, 'บัญชีสินทรัพย์') || (!!keeperOf && looksAfter(u, keeperOf))
  || (!!found.location && looksAfter(u, { plant, location: found.location }));

export interface Head { costCenter: string | null; name: string | null }
/** The department that answers for an area is the cost center
 *  with the most items there. One area, one signature. */
export async function headsOf(db: Db, no: string): Promise<Map<string, Head>> {
  const expected = await db.q('select item_id, location from ams_count_expected where round_no = $1', [no]);
  const items = await findItems(db, 'i.item_id = any($1)', [expected.map(e => e.item_id)]);
  const costCenter = new Map(items.map(i => [i.item_id, i.cost_center as string | null]));
  const heads = await peopleWith(db, 'หัวหน้าแผนก');
  const areas = await db.q('select location from ams_count_area where round_no = $1', [no]);
  return new Map(areas.map(({ location }) => {
    const most = mostOf(expected.filter(e => e.location === location).map(e => costCenter.get(e.item_id)));
    return [location, { costCenter: most, name: heads.find(h => most && h.cost_center === most)?.name ?? null }];
  }));
}
function mostOf(all: (string | null | undefined)[]): string | null {
  const known = all.filter(c => c != null);
  const times = (one: string) => known.filter(c => c === one).length;
  return [...new Set(known)].sort((a, b) => times(b) - times(a))[0] ?? null;
}
/** An area where nothing has a cost center yet would wait for ever, so any head may sign it. */
export const maySign = (u: User, costCenter: string | null | undefined) =>
  costCenter ? leads(u, costCenter) : has(u, 'หัวหน้าแผนก');
