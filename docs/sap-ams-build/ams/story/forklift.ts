// The forklift goes to the warehouse in Bangna, RQ-2027-0022. A request for another cost center has no
// pages in this book, so the story writes its rows itself: the old department asks, the new one approves,
// and only accounting changes SAP. AMS sends nothing, because plant and cost center belong to accounting.
import { now, today } from '../server/clock.ts';
import type { Db } from '../server/db.ts';
import { changeItem } from '../server/items.ts';
import { itemId } from './seed.ts';

const NO = 'RQ-2027-0022', FORKLIFT = itemId(31), DAY = '2027-04-01';
const BANGNA = { plant: '1100', location: 'WH01', room: null }, COST_CENTER = '0000001030';

export const ask = (db: Db) => db.tx(async t => {
  await t.q(
    `insert into ams_request (request_no, type, status, reason, to_plant, to_location, to_cost_center,
                              requested_by, requested_on, approved_by, approved_on)
     values ($1, 'เปลี่ยน cost center', 'รออนุมัติ', 'คลังบางนาต้องใช้รถยก', $2, $3, $4,
             'prod.head', '2027-03-29', 'wh.head', '2027-03-30')`, [NO, BANGNA.plant, BANGNA.location, COST_CENTER]);
  await t.q('insert into ams_request_item (request_no, item_id) values ($1, $2)', [NO, FORKLIFT]);
});

/** It has arrived: the place changes at once, the request waits for accounting. */
export const arrive = (db: Db) => db.tx(async t => {
  await t.q(
    `insert into ams_move (item_id, from_plant, from_location, from_room,
                           to_plant, to_location, moved_on, recorded_at, request_no)
     select item_id, plant, location, room, $2, $3, $4, $5, $6 from ams_item where item_id = $1`,
    [FORKLIFT, BANGNA.plant, BANGNA.location, DAY, now().toISOString(), NO]);
  await changeItem(t, FORKLIFT, BANGNA, 'wh.keeper');
  await t.q(`update ams_request set status = 'รอบัญชี', confirmed_by = 'wh.keeper', confirmed_at = $2 where request_no = $1`,
    [NO, now().toISOString()]);
});

/** The morning after AMS has read the new cost center in SAP. Only then is the request finished. */
export async function finish(db: Db) {
  const read = await db.one(
    `select cost_center from ams_sap_link join ams_sap_asset using (company_code, asset_no, sub_no)
     where item_id = $1 and valid_to is null order by read_at desc limit 1`, [FORKLIFT]);
  if (read!.cost_center !== COST_CENTER) throw new Error(`SAP still has cost center ${read!.cost_center} for the forklift`);
  await db.q(
    `update ams_request set status = 'เสร็จ', posted_by = 'acc.asset', posted_on = $2, effective_on = $3, company_code = '1000'
     where request_no = $1`, [NO, today(), DAY]);
}
