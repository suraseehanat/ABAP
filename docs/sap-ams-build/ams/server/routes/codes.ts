// Codes belong to SAP, here they can only be opened. Rooms
// belong to AMS, because SAP takes any text as a room.
import { ROOM_LENGTH, roomName, roomSound } from '../../shared/room.ts';
import type { CodePage, Renamed, Role, Room } from '../../shared/types.ts';
import { now, today } from '../clock.ts';
import { audit, type Db } from '../db.ts';
import { AppError, need, type Ctx, type Route } from '../http.ts';
import { inWords } from '../jobs/codes.ts';
import { findRuns } from '../jobs/runs.ts';

const NEW = 'ใหม่ รอเปิดใช้', OPEN = 'ใช้อยู่', CLOSED = 'ปิดไม่ให้เลือก';

async function codes({ db }: Ctx): Promise<CodePage> {
  const [lastRun = null] = await findRuns(db, `mode = 'codes'`, []);
  return {
    lastRun,
    plants: await db.q('select plant, name, status from ams_ref_plant order by plant'),
    locations: await db.q(
      `select plant, location, name, status, (select count(*)::int from ams_item i
                where (i.plant, i.location) = (l.plant, l.location) and i.status <> 'ตัดออกแล้ว') as items
       from ams_ref_location l order by plant, location`),
    costCenters: await db.q(
      `select controlling_area as "controllingArea", cost_center as "costCenter", name, status
       from ams_ref_cost_center where $1 between valid_from and valid_to order by 1, 2`, [today()]),
    renamed: await renamedSince(db, lastRun?.startedAt ?? now().toISOString()),
  };
}
/** A cost center can have its new name only from its next
 *  period on, while the list shows the name of today. */
async function renamedSince(db: Db, since: string): Promise<Renamed[]> {
  const rows = await db.q(
    `select table_name, row_key, old_value, new_value, valid_from
     from ams_audit left join ams_ref_cost_center on table_name = 'ams_ref_cost_center'
       and row_key = concat_ws(' ', controlling_area, cost_center, valid_to)
     where table_name like 'ams_ref_%' and field = 'name'
       and changed_by = 'SAP' and changed_at >= $1
     order by table_name, row_key`, [since]);
  return rows.map(r => {
    const { what, code, of } = inWords(r.table_name, r.row_key);
    const plant = what === 'ที่ตั้ง' ? of : null;
    return { what, code, plant, validFrom: r.valid_from, from: r.old_value, to: r.new_value };
  });
}

/** Opens one plant, location or cost center that came from SAP. Opening it twice changes nothing. */
const open = ({ db, body, user }: Ctx) => db.tx(async t => {
  const [table, key] = tableOf(body), values = Object.values(key).map(String);
  const where = Object.keys(key).map((column, i) => `${column} = $${i + 1}`).join(' and ');
  const rows = await t.q(`select status from ${table} where ${where} for update`, values);
  need(rows.length, 404, 'code_unknown');
  need(rows.some(r => r.status !== CLOSED), 409, 'code_closed');
  if (table === 'ams_ref_location') await plantIsOpen(t, body.plant);
  const opened = await t.q(`update ${table} set status = '${OPEN}' where ${where} and status = '${NEW}' returning 1`, values);
  if (opened.length) await audit(t, table, values.join(' '), 'status', NEW, OPEN, user.userId, now());
});
function tableOf(body: any): [string, Record<string, string>] {
  if (body.costCenter) return ['ams_ref_cost_center', { controlling_area: body.controllingArea, cost_center: body.costCenter }];
  if (body.location) return ['ams_ref_location', { plant: body.plant, location: body.location }];
  return ['ams_ref_plant', { plant: body.plant }];
}
async function plantIsOpen(t: Db, plant: string) {
  const row = await t.one('select status from ams_ref_plant where plant = $1', [plant]);
  need(row!.status === OPEN, 409, 'code_plant_first');
}

const rooms = (db: Db) => db.q<Room>(
  `select plant, location, room, (select count(*)::int from ams_item i where i.status <> 'ตัดออกแล้ว'
            and (i.plant, i.location, i.room) = (r.plant, r.location, r.room)) as items
   from ams_room r order by plant, location, room`);

/** sure: the user has seen the room with the similar name and means another one. */
const addRoom = ({ db, body, user }: Ctx) => db.tx(async t => {
  const plant = String(body.plant), location = String(body.location), room = roomName(String(body.room ?? ''));
  need(room && room.length <= ROOM_LENGTH, 400, 'room_length');
  // the lock on the location makes two people take turns, so the second one sees the room of the first
  const place = await t.one(
    'select status from ams_ref_location where plant = $1 and location = $2 for update', [plant, location]);
  need(place, 404, 'code_unknown');
  need(place!.status !== CLOSED, 409, 'code_closed');
  const there = (await rooms(t)).filter(r => r.plant === plant && r.location === location);
  need(!there.some(r => r.room === room), 409, 'room_exists');
  const similar = there.find(r => roomSound(r.room) === roomSound(room));
  if (similar && body.sure !== true) throw new AppError(409, 'room_similar', { room: similar.room });
  await t.q('insert into ams_room values ($1, $2, $3)', [plant, location, room]);
  await audit(t, 'ams_room', `${plant} ${location} ${room}`, 'room', null, room, user.userId, now());
  return { room };
});

const ADMIN: Role[] = ['ผู้ดูแลระบบ AMS'], READERS: Role[] = [...ADMIN, 'ผู้ตรวจสอบ'];
export const routes: Route[] = [
  { method: 'GET', path: '/api/codes', who: READERS, run: codes },
  { method: 'POST', path: '/api/codes/open', who: ADMIN, run: open },
  { method: 'GET', path: '/api/rooms', who: READERS, run: c => rooms(c.db) },
  { method: 'POST', path: '/api/rooms', who: ADMIN, run: addRoom },
];
