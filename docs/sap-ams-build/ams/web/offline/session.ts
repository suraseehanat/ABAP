// Who is logged on, also without a network. In a hall without signal nobody answers /me, so the phone goes on with the user it
// knew last. That opens only what lies on the phone: the server still checks every call.
import type { User } from '../../shared/types.ts';
import { api, noAnswer, type ApiError } from '../api.ts';
import { keepSending } from './send.ts';
import { dropUser, keepUser, lastUser, phone } from './store.ts';

const LEFT = 'ams-left', PATIENCE = 3000;
let stop = () => { };

export async function whoAmI(): Promise<User> {
  if (localStorage.getItem(LEFT)) await leave();
  const last = lastUser();
  const answer = api.get<User>('/me').catch((e: ApiError) => {
    if (last && noAnswer(e)) return last;
    throw e;
  });
  // one bar of signal, but nothing comes through: after three seconds the last user will do
  const enough = new Promise<User>(ok => { if (last) setTimeout(() => ok(last), PATIENCE); });
  const user = await Promise.race([answer, enough]);
  keepUser(user);
  stop();
  stop = keepSending(user);                           // on every page, not only while somebody is counting
  return user;
}
export async function login(userId: string, password: string): Promise<User> {
  await api.post('/login', { userId, password });
  localStorage.removeItem(LEFT);                      // the new cookie has taken the place of the old one
  return whoAmI();
}
/** Whoever finds the phone after a logout must not see the list. Lines that wait stay, until their owner logs on here again.
 *  When only the session has ended nobody calls this: the counter goes on, and the lines wait for his next login. */
export async function logout() {
  stop();
  localStorage.setItem(LEFT, '1');
  dropUser();
  await Promise.allSettled([phone().then(db => db.clear('lists')), leave()]);
}
/** Only the server can end a session, the page cannot delete its cookie. Without a network it is told at the next start. */
async function leave() {
  await api.post('/logout').catch((e: ApiError) => { if (e.status !== 401) throw e; });
  localStorage.removeItem(LEFT);
}
