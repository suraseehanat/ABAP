// Login and rights. The built-in login keeps the book runnable; a company replaces login() with its own single sign-on.
import { createHash, randomBytes, scryptSync, timingSafeEqual } from 'node:crypto';
import type { IncomingMessage } from 'node:http';
import type { Item, Role, User, UserRole } from '../shared/types.ts';
import { now, today } from './clock.ts';
import type { Db } from './db.ts';

const HOURS = 10;                                     // one shift and a bit
const hash = (token: string) => createHash('sha256').update(token).digest('hex');

export const hashPassword = (password: string, salt = randomBytes(16).toString('hex')) =>
  `${salt}:${scryptSync(password, salt, 32).toString('hex')}`;
const matches = (password: string, stored: string) => {
  const [salt, want] = stored.split(':');
  return timingSafeEqual(scryptSync(password, salt, 32), Buffer.from(want, 'hex'));
};

/** A new session for the right password, otherwise null. The browser gets the token, the database only its hash. */
export async function login(db: Db, userId: string, password: string): Promise<string | null> {
  const u = await db.one('select user_id, password_hash from ams_user where user_id = $1 and active', [userId]);
  const ok = matches(password, u?.password_hash ?? hashPassword('no such user'));   // the same work for an unknown user
  if (!u || !ok) return null;
  const token = randomBytes(32).toString('base64url');
  await db.q('insert into ams_session values ($1, $2, $3)', [hash(token), u.user_id, new Date(now().getTime() + HOURS * 3600_000).toISOString()]);
  return token;
}
export const logout = (db: Db, req: IncomingMessage) => db.q('delete from ams_session where token_hash = $1', [hash(cookie(req))]);
export const cookieFor = (token: string) =>
  `ams=${token}; HttpOnly; SameSite=Lax; Path=/; Max-Age=${token ? HOURS * 3600 : 0}${process.env.AMS_HTTPS === '1' ? '; Secure' : ''}`;
const cookie = (req: IncomingMessage) => /(?:^|; )ams=([^;]+)/.exec(req.headers.cookie ?? '')?.[1] ?? '';

export async function userOf(db: Db, req: IncomingMessage): Promise<User | null> {
  const token = cookie(req);
  if (!token) return null;
  const s = await db.one('select user_id from ams_session where token_hash = $1 and expires_at > $2', [hash(token), now().toISOString()]);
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
/** Is the item in the area, the department or the hands of this user? */
export const looksAfter = (u: User, i: Pick<Item, 'plant' | 'location'>) =>
  u.roles.some(r => r.role === 'ผู้ดูแลพื้นที่' && (!r.plant || r.plant === i.plant) && (!r.location || r.location === i.location));
export const leads = (u: User, costCenter: string | null | undefined) =>
  u.roles.some(r => r.role === 'หัวหน้าแผนก' && (!r.cost_center || r.cost_center === costCenter));
export const holds = (u: User, i: Pick<Item, 'holderNo'>) => !!u.employeeNo && u.employeeNo === i.holderNo;

export type Sight = 'full' | 'name';                  // 'name': only what it is called and whom to ask
export const sight = (u: User, i: Pick<Item, 'plant' | 'location' | 'holderNo'>, costCenter?: string | null): Sight =>
  has(u, 'บัญชีสินทรัพย์', 'ผู้ดูแลระบบ AMS', 'ผู้ตรวจสอบ') || looksAfter(u, i) || leads(u, costCenter) || holds(u, i) ? 'full' : 'name';
/** Amounts of area 01: not for holders and not for the AMS administrator. */
export const seesMoney = (u: User, i: Pick<Item, 'plant' | 'location'>, costCenter?: string | null) =>
  has(u, 'บัญชีสินทรัพย์', 'ผู้ตรวจสอบ') || looksAfter(u, i) || leads(u, costCenter);
