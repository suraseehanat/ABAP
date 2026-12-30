// Who is logged on, also without a network. In a hall without signal nobody answers /me, so the phone remembers the user it
// knew last. That opens only what lies on the phone: the server still checks every call.
import type { User } from '../../shared/types.ts';
import { api, type ApiError } from '../api.ts';
import { keepSending } from './send.ts';

const KEY = 'ams-user', PATIENCE = 3000;
let stop = () => { };

export async function whoAmI(): Promise<User> {
  const last: User | null = JSON.parse(localStorage.getItem(KEY) ?? 'null');
  const answer = api.get<User>('/me').catch((e: ApiError) => {
    if (last && e.code === 'offline') return last;
    throw e;
  });
  // one bar of signal, but nothing comes through: after three seconds the last user will do
  const enough = new Promise<User>(ok => { if (last) setTimeout(() => ok(last), PATIENCE); });
  const user = await Promise.race([answer, enough]);
  localStorage.setItem(KEY, JSON.stringify(user));
  stop();
  stop = keepSending(user);                           // on every page, not only while somebody is counting
  return user;
}
/** Whoever finds the phone after a logout must not see the list. When only the session has ended, the lines wait for the
 *  next login. */
export function forget() {
  stop();
  localStorage.removeItem(KEY);
}
