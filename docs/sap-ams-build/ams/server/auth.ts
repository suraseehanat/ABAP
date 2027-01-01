// Login and rights. The built-in login keeps the book runnable;
// a company replaces login() with its own single sign-on.
import { createHash, randomBytes, scrypt, timingSafeEqual, type ScryptOptions } from 'node:crypto';
import type { IncomingMessage } from 'node:http';
import { promisify } from 'node:util';
import type { Item, Role, User, UserRole } from '../shared/types.ts';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';

const HOURS = 10;                                     // one shift and a bit
const hash = (token: string) => createHash('sha256').update(token).digest('hex');

// Slow on purpose: whoever steals the table can try only a few passwords in a second. These are the
// values OWASP asks for with 16 MB of memory. After a change of them no old password fits any more
const COST: ScryptOptions = { N: 16384, r: 8, p: 5 };
const scryptHash = promisify<string, string, number, ScryptOptions, Buffer>(scrypt);
const slowHash = (password: string, salt: string) => scryptHash(password, salt, 32, COST);
export async function hashPassword(password: string, salt = randomBytes(16).toString('hex')) {
  return `${salt}:${(await slowHash(password, salt)).toString('hex')}`;
}
async function matches(password: string, stored: string) {
  const [salt, hex = ''] = stored.split(':');
  const is = await slowHash(password, salt), want = Buffer.from(hex, 'hex');
  // another length: that is no hash, for example a password somebody has typed into the table
  return want.length === is.length && timingSafeEqual(is, want);
}
/** For a name nobody has: the same work as for a real one, or the time would tell which names exist. */
const NOBODY = `${randomBytes(16).toString('hex')}:${randomBytes(32).toString('hex')}`;

/** A new session for the right password, otherwise null. The
 *  browser gets the token, the database only its hash. */
export async function login(db: Db, userId: string, password: string): Promise<string | null> {
  const u = await db.one('select user_id, password_hash from ams_user where user_id = $1 and active', [userId]);
  const ok = await matches(password, u?.password_hash ?? NOBODY);
  if (!u?.password_hash || !ok) return null;          // without a hash the user logs on somewhere else
  const token = randomBytes(32).toString('base64url'), end = new Date(now().getTime() + HOURS * 3600_000);
  await db.q('insert into ams_session values ($1, $2, $3)', [hash(token), u.user_id, end.toISOString()]);
  return token;
}
/** Nobody logs off when he only closes the browser, and then his row would stay here for ever. */
export const clearSessions = (db: Db) =>
  db.q('delete from ams_session where expires_at <= $1', [now().toISOString()]);
export const logout = (db: Db, req: IncomingMessage) =>
  db.q('delete from ams_session where token_hash = $1', [hash(cookie(req))]);
export function cookieFor(token: string) {
  const age = token ? HOURS * 3600 : 0, https = process.env.AMS_HTTPS === '1' ? '; Secure' : '';
  return `ams=${token}; HttpOnly; SameSite=Lax; Path=/; Max-Age=${age}${https}`;
}
const cookie = (req: IncomingMessage) => /(?:^|; )ams=([^;]+)/.exec(req.headers.cookie ?? '')?.[1] ?? '';

export async function userOf(db: Db, req: IncomingMessage): Promise<User | null> {
  const token = cookie(req);
  if (!token) return null;
  const s = await db.one('select user_id from ams_session where token_hash = $1 and expires_at > $2',
    [hash(token), now().toISOString()]);
  return s ? loadUser(db, s.user_id) : null;
}
export async function loadUser(db: Db, userId: string): Promise<User | null> {
  const u = await db.one('select user_id, name, employee_no from ams_user where user_id = $1 and active', [userId]);
  if (!u) return null;
  const roles = await db.q<UserRole>(
    `select role, company_code, plant, location, cost_center from ams_user_role
     where user_id = $1 and valid_from <= $2 and (valid_to is null or valid_to >= $2)`, [userId, today()]);
  return { userId: u.user_id, name: u.name, employeeNo: u.employee_no, roles };
}

export const has = (u: User, ...roles: Role[]) => u.roles.some(r => roles.includes(r.role));
type Where = Pick<Item, 'plant' | 'location'>;
/** Is the item in the area, the department or the hands of this user? */
export const looksAfter = (u: User, i: Where) => u.roles.some(r =>
  r.role === 'ผู้ดูแลพื้นที่' && (!r.plant || r.plant === i.plant) && (!r.location || r.location === i.location));
export const leads = (u: User, costCenter: string | null | undefined) =>
  u.roles.some(r => r.role === 'หัวหน้าแผนก' && (!r.cost_center || r.cost_center === costCenter));
export const holds = (u: User, i: Pick<Item, 'holderNo'>) => !!u.employeeNo && u.employeeNo === i.holderNo;

export type Sight = 'full' | 'name';                  // 'name': only what it is called and whom to ask
export function sight(u: User, i: Where & Pick<Item, 'holderNo'>, costCenter?: string | null): Sight {
  const all = has(u, 'บัญชีสินทรัพย์', 'ผู้ดูแลระบบ AMS', 'ผู้ตรวจสอบ');
  return all || looksAfter(u, i) || leads(u, costCenter) || holds(u, i) ? 'full' : 'name';
}
/** Amounts of area 01: not for holders and not for the AMS administrator. */
export const seesMoney = (u: User, i: Where, costCenter?: string | null) =>
  has(u, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ') || looksAfter(u, i) || leads(u, costCenter);
