// Logging on and off. These three routes are the only ones that know about cookies.
import { clearSessions, cookieFor, login, logout } from '../auth.ts';
import { AppError, type Route } from '../http.ts';

export const routes: Route[] = [
  { method: 'POST', path: '/api/login', who: 'public', run: async c => {
    const token = await login(c.db, String(c.body.userId ?? ''), String(c.body.password ?? ''));
    if (!token) throw new AppError(401, 'login_failed');
    await clearSessions(c.db);
    c.res.setHeader('set-cookie', cookieFor(token));
  } },
  { method: 'POST', path: '/api/logout', who: 'login', run: async c => {
    await logout(c.db, c.req);
    c.res.setHeader('set-cookie', cookieFor(''));
  } },
  { method: 'GET', path: '/api/me', who: 'login', run: async c => c.user },
];
