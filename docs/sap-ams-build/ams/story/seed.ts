// The sample company on the day AMS goes live, 11 January
// 2027. Same numbers as the asset accounting handbook.
import { hashPassword } from '../server/auth.ts';
import { now } from '../server/clock.ts';
import type { Db } from '../server/db.ts';
import type { ItemStatus } from '../shared/types.ts';

export const PASSWORD = 'demo';
const PLANTS = [['1000', 'Rayong Plant'], ['1100', 'Bangna DC']];
const LOCATIONS = [
  ['1000', 'WELD', 'Welding area'], ['1000', 'PRESS', 'Press shop'], ['1000', 'PAINT', 'Painting area'],
  ['1000', 'OFFICE', 'Office building'], ['1100', 'WH01', 'Warehouse Bangna'],
];
const ROOMS = [
  ['WELD', 'W-01'], ['WELD', 'W-02'], ['PRESS', 'P-01'], ['PRESS', 'P-02'], ['PAINT', 'PT-01'], ['OFFICE', 'B-201'],
];
const COST_CENTERS = [
  ['0000001010', 'Production'], ['0000001020', 'Maintenance'], ['0000001030', 'Warehouse Bangna'], ['0000001040', 'Office'],
];

// user, name, employee number, roles: [role, plant, location, cost center]
type Role = [string, string?, string?, string?];
const USERS: [string, string, string | null, Role[]][] = [
  ['weld.keeper', 'ผู้ดูแลพื้นที่เชื่อม', null, [['ผู้ดูแลพื้นที่', '1000', 'WELD']]],
  ['press.keeper', 'ผู้ดูแลพื้นที่ปั๊มเหล็ก', null, [['ผู้ดูแลพื้นที่', '1000', 'PRESS']]],
  ['paint.keeper', 'ผู้ดูแลพื้นที่พ่นสี', null, [['ผู้ดูแลพื้นที่', '1000', 'PAINT']]],
  ['office.keeper', 'ผู้ดูแลอาคารสำนักงาน', null, [['ผู้ดูแลพื้นที่', '1000', 'OFFICE']]],
  ['wh.keeper', 'ผู้ดูแลคลังบางนา', null, [['ผู้ดูแลพื้นที่', '1100', 'WH01']]],
  ['prod.head', 'หัวหน้าฝ่ายผลิต', null, [['หัวหน้าแผนก', undefined, undefined, '0000001010']]],
  ['office.head', 'หัวหน้าสำนักงาน', null, [['หัวหน้าแผนก', undefined, undefined, '0000001040']]],
  ['wh.head', 'หัวหน้าคลังบางนา', null, [['หัวหน้าแผนก', undefined, undefined, '0000001030']]],
  ['acc.asset', 'บัญชีสินทรัพย์', null, [['บัญชีสินทรัพย์']]],
  ['ams.admin', 'ผู้ดูแลระบบ AMS', null, [['ผู้ดูแลระบบ AMS']]],
  ['auditor', 'ผู้ตรวจสอบ', null, [['ผู้ตรวจสอบ']]],
  ['staff.061', 'พนักงาน 10000061', '10000061', [['ผู้ถือครอง']]],
  ['staff.074', 'พนักงาน 10000074', '10000074', [['ผู้ถือครอง']]],
  ['count.a', 'คนนับ ก', '10000081', [['ผู้ถือครอง']]],
  ['count.b', 'คนนับ ข', '10000082', [['ผู้ถือครอง']]],
  ['count.c', 'คนนับ ค', '10000083', [['ผู้ถือครอง']]],
];

// Everything of plant 1000 on that day: item, tag, name, category, serial number, location, room,
// holder, the day it came, SAP number, and the day the number begins when that is another day.
type Text = string | null;
type Thing = [number, string, string, string, Text, Text, Text, Text, Text, string, string?];
const CHAIRS = Array.from({ length: 50 }, (_, i): Thing => [101 + i, `TC-FN-${String(101 + i).padStart(4, '0')}`,
  'เก้าอี้สำนักงาน', 'เก้าอี้', null, 'OFFICE', 'B-201', null, '2026-01-05', '500003-0', '2026-01-01']);
const THINGS: Thing[] = [
  [1, 'TC-BD-0001', 'อาคารโรงงานระยอง', 'อาคาร', null, null, null, null, null, '110001-0', '2017-01-01'],
  [5, 'TC-MC-0005', 'ชุดเชื่อม MIG', 'เครื่องเชื่อม', 'MG-2212-114', 'WELD', 'W-01', null, '2023-01-05', '200005-0'],
  [6, 'TC-MC-0006', 'เครื่องเจาะ', 'เครื่องเจาะ', 'DP-2306-020', 'PRESS', 'P-01', null, '2023-07-03', '200006-0'],
  [7, 'TC-MC-0007', 'เครื่องอัดไฮดรอลิก 60 ตัน', 'เครื่องปั๊ม', 'HP60-2503-007', 'PRESS', 'P-01', null, '2025-04-01', '200007-0'],
  [8, 'TC-MC-0008', 'เครื่องตัดเหล็ก 3 เมตร', 'เครื่องตัด', 'SH30-2412-033', 'PRESS', 'P-02', null, '2025-01-06', '200008-0'],
  [9, 'TC-MC-0009', 'เครื่องพับเหล็ก 100 ตัน', 'เครื่องพับ', 'PB100-2312-009', 'PRESS', 'P-02', null, '2024-01-08', '200009-0'],
  [12, 'TC-MC-0012', 'เครื่องเชื่อมจุด 35 kVA', 'เครื่องเชื่อม', 'SW35-2611-078', 'WELD', 'W-01', null, '2026-12-09', '200012-0'],
  [31, 'TC-VH-0005', 'รถยก 2.5 ตัน', 'รถยก', 'FL25-2412-501', 'PRESS', null, null, '2025-01-10', '310005-0'],
  [30, 'TC-VH-0004', 'รถยนต์นั่ง', 'รถยนต์', null, 'OFFICE', null, null, '2027-01-05', '310004-0'],
  [41, 'TC-IT-0011', 'โน้ตบุ๊ก 14 นิ้ว (เครื่องเก่า)', 'โน้ตบุ๊ก', 'NB14-2305-311', 'OFFICE', 'B-201', null, '2023-06-01', '320011-0'],
  [45, 'TC-IT-0015', 'โน้ตบุ๊ก 14 นิ้ว', 'โน้ตบุ๊ก', 'NB14-2606-815', 'OFFICE', 'B-201', '10000061', '2026-07-01', '320015-0'],
  [47, 'TC-IT-0017', 'เครื่องสำรองไฟ 10 kVA', 'เครื่องสำรองไฟ', 'UP10-2612-417', 'OFFICE', 'B-201', null, '2027-01-10', '200015-0'],
  ...CHAIRS,
];
export const itemId = (n: number) => `M-${String(n).padStart(6, '0')}`;
export function assetKey(asset: string) {
  const [number, sub] = asset.split('-');
  return { companyCode: '1000', assetNo: number.padStart(12, '0'), subNo: sub.padStart(4, '0') };
}

/** One thing: itself, the SAP number it uses, and the first line
 *  of its history. Its label number has to be there already. */
export interface NewItem {
  n: number; parent?: number; tag: string; name: string; category: string; serial: string | null;
  status?: ItemStatus; plant: string; location: string | null; room: string | null; holder?: string | null;
  received: string | null; asset?: string; from?: string; reason?: string; noSap?: string;
}
export async function addItem(t: Db, i: NewItem) {
  const id = itemId(i.n), status = i.status ?? 'พร้อมใช้', place = [i.plant, i.location, i.room, i.holder ?? null];
  await t.q(
    `insert into ams_item (item_id, parent_item_id, tag_no, name, category, serial_no, status, no_sap_reason,
                           plant, location, room, holder_no, received_on, ready_on)
     values ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14)`,
    [id, i.parent ? itemId(i.parent) : null, i.tag, i.name, i.category, i.serial, status, i.noSap ?? null,
      ...place, i.received, status === 'พร้อมใช้' ? i.received : null]);
  await t.q(
    `insert into ams_move (item_id, to_plant, to_location, to_room, to_holder, moved_on, recorded_at)
     values ($1, $2, $3, $4, $5, $6, $7)`, [id, ...place, i.received ?? '2026-12-31', now().toISOString()]);
  if (i.asset) await addLink(t, i.n, i.asset, i.from!, i.reason!);
}
export async function addLink(t: Db, n: number, asset: string, from: string, reason: string) {
  const k = assetKey(asset);
  await t.q('insert into ams_sap_link values ($1, $2, $3, $4, $5, null, $6)',
    [itemId(n), k.companyCode, k.assetNo, k.subNo, from, reason]);
}

/** Fills an empty database. The copy of SAP stays empty: the first reading round fills it. */
export async function seed(db: Db) {
  await db.tx(async t => {
    await t.q(`insert into ams_migration (name) values ('sample company')`);      // server/index.ts looks for it
    await t.q(`insert into ams_company values ('1000', '01', 2025, '2026-12-31')`);
    for (const p of PLANTS) await t.q(`insert into ams_ref_plant values ($1, '1000', $2, 'ใช้อยู่')`, p);
    for (const l of LOCATIONS) await t.q(`insert into ams_ref_location values ($1, $2, $3, 'ใช้อยู่')`, l);
    for (const c of COST_CENTERS)
      await t.q(`insert into ams_ref_cost_center values ('1000', $1, '9999-12-31', '2017-01-01', $2, 'ใช้อยู่')`, c);
    for (const r of ROOMS) await t.q(`insert into ams_room values ('1000', $1, $2)`, r);
    await addUsers(t);
    for (const [n, tag, name, category, serial, location, room, holder, received, asset, from = received!] of THINGS) {
      await t.q(`insert into ams_tag values ($1, $2, 'ams.admin', '2026-12-14T10:00:00+07:00', null, null)`,
        [tag, `ติดป้ายครั้งแรก ${itemId(n)}`]);
      await t.q(`insert into ams_tag_print values ($1, 1, 'ใบแรก', 'ams.admin', '2027-01-11T08:00:00+07:00')`, [tag]);
      const place = { plant: '1000', location, room, holder };
      await addItem(t, { n, tag, name, category, serial, ...place, received, asset, from, reason: 'ซื้อเข้า' });
    }
    // the arm of the welding machine and the compressor are
    // ordered: their numbers are taken, the goods are not here yet
    for (const [tag, what] of [['TC-MC-0013', 'แขนกลของเครื่องเชื่อมจุด'], ['TC-MC-0014', 'PR 10000310']])
      await t.q(`insert into ams_tag values ($1, $2, 'acc.asset', '2027-01-05T11:00:00+07:00', null, null)`, [tag, what]);
  });
}
async function addUsers(t: Db) {
  const secret = await hashPassword(PASSWORD);
  for (const [id, name, no, roles] of USERS) {
    await t.q('insert into ams_user (user_id, name, employee_no, password_hash) values ($1, $2, $3, $4)', [id, name, no, secret]);
    for (const [role, plant, location, cc] of roles)
      await t.q(`insert into ams_user_role values ($1, $2, '1000', $3, $4, $5, '2027-01-11', null)`,
        [id, role, plant ?? null, location ?? null, cc ?? null]);
  }
}
