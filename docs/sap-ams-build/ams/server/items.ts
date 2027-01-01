// Items as the other modules need them: read one or many,
// cut to what the user may see, change with an audit trail.
import { UNDER_CONSTRUCTION } from '../shared/sap.ts';
import type { Item, ItemStatus, SapAsset, User } from '../shared/types.ts';
import { seesMoney, sight } from './auth.ts';
import { now, today } from './clock.ts';
import { audit, type Db } from './db.ts';

// One row per item, with the SAP number that is open today and the newest plan row of the main area.
// In this book an item has one number at a time: when there should be more, all parts of AMS take
// the newest. A retired item keeps its last one, the head of its department still has to find it.
// The keeper is whoever has the role today, by the rule of loadUser (auth.ts).
// day is the place of today among the parameters, for example $2.
const select = (day: string) => `
  select i.*, k.name as keeper_name,
         l.company_code, l.asset_no, l.sub_no,
         s.asset_class, s.description, s.cost_center, s.plant as sap_plant, s.location as sap_location, s.room as sap_room,
         s.holder_no as sap_holder, s.tag_no as sap_tag, s.serial_no as sap_serial, s.quantity,
         s.first_acq_date, s.deactivation_date, s.completeness, s.apc, s.read_at
  from ams_item i
  left join lateral (select * from ams_sap_link x
                     where x.item_id = i.item_id and (x.valid_to is null or i.status = 'ตัดออกแล้ว')
                     order by x.valid_from desc limit 1) l on true
  left join lateral (select * from ams_sap_asset a join ams_company c using (company_code)
                     where (a.company_code, a.asset_no, a.sub_no) = (l.company_code, l.asset_no, l.sub_no)
                       and a.area = c.main_area and a.value_type = 'plan' order by a.value_date desc limit 1) s on true
  left join lateral (select u.name from ams_user_role r join ams_user u using (user_id)
                     where r.role = 'ผู้ดูแลพื้นที่' and r.plant = i.plant
                       and r.location = i.location and u.active
                       and r.valid_from <= ${day} and (r.valid_to is null or r.valid_to >= ${day})
                     order by u.user_id limit 1) k on true`;
type Row = Record<string, any>;

export const findItems = (db: Db, where = 'true', params: unknown[] = [], tail = 'order by i.item_id') =>
  db.q<Row>(`${select(`$${params.length + 1}`)} where ${where} ${tail}`, [...params, today()]);
export const itemRow = async (db: Db, itemId: string): Promise<Row | undefined> =>
  (await findItems(db, 'i.item_id = $1', [itemId]))[0];
export const itemByTag = async (db: Db, tag: string): Promise<Row | undefined> =>
  (await findItems(db, 'i.tag_no = $1', [tag]))[0];

/** The accounting status is worked out, never stored. The first rule that fits wins. */
export function accountStatus(r: Row): string {
  if (r.status === 'ตัดออกแล้ว') return 'ตัดออกหรือโอนออกแล้ว';
  if (!r.asset_no) return `ยังไม่มีเลข SAP${r.no_sap_reason ? ` (${r.no_sap_reason})` : ''}`;
  // AMS does not know what accounting has done, and must not guess
  if (!r.read_at) return 'ยังไม่ได้อ่านจาก SAP';
  if (r.deactivation_date) return 'ตัดออกหรือโอนออกแล้ว';
  if (r.asset_class === UNDER_CONSTRUCTION) return 'ยังสร้างหรือติดตั้งไม่เสร็จ';
  if (!r.first_acq_date) return 'รอบัญชีลงมูลค่า';
  if (Number(r.apc) === 0) return 'ไม่มีมูลค่า';
  return 'มีมูลค่าแล้ว';
}

const sapPart = (r: Row): SapAsset | null => r.asset_no && r.read_at ? {
  companyCode: r.company_code, assetNo: r.asset_no, subNo: r.sub_no,
  assetClass: r.asset_class, description: r.description, costCenter: r.cost_center,
  plant: r.sap_plant, location: r.sap_location, room: r.sap_room, holderNo: r.sap_holder,
  tagNo: r.sap_tag, serialNo: r.sap_serial, quantity: r.quantity, firstAcqDate: r.first_acq_date,
  deactivationDate: r.deactivation_date, completeness: r.completeness, readAt: r.read_at,
} : null;

/** The answer for this user. What the user may not see is not in the answer at all. */
export function toItem(r: Row, user: User): Item {
  const name = {
    itemId: r.item_id, tagNo: r.tag_no, name: r.name, status: r.status as ItemStatus,
    plant: r.plant, location: r.location, keeper: r.keeper_name ?? '-',
  };
  if (!maySee(r, user)) return { ...name, room: null };
  return {
    ...name, room: r.room, holderNo: r.holder_no,
    parentItemId: r.parent_item_id, category: r.category, serialNo: r.serial_no,
    receivedOn: r.received_on, readyOn: r.ready_on, warrantyEnd: r.warranty_end,
    sap: sapPart(r), accountStatus: accountStatus(r),
  };
}
/** May this user see everything about the item? The others get its name and whom to ask. */
export const maySee = (r: Row, user: User) =>
  sight(user, { plant: r.plant, location: r.location, holderNo: r.holder_no }, r.cost_center) === 'full';
export const maySeeMoney = (r: Row, user: User) => seesMoney(user, r as any, r.cost_center);

/** Changes fields of an item and writes one audit line per field that really changed. */
export async function changeItem(db: Db, itemId: string, to: Record<string, string | null>, by: string) {
  const was = await db.one('select * from ams_item where item_id = $1 for update', [itemId]);
  const fields = Object.keys(to).filter(f => (was![f] ?? null) !== (to[f] ?? null));
  if (!fields.length) return;
  const set = fields.map((f, i) => `${f} = $${i + 2}`).join(', ');
  await db.q(`update ams_item set ${set} where item_id = $1`, [itemId, ...fields.map(f => to[f])]);
  for (const f of fields) await audit(db, 'ams_item', itemId, f, was![f], to[f], by, now());
}
