import { say } from '../shared/messages.ts';

/** An answer of the server that the user has to read. message is already in Thai. */
export class ApiError extends Error {
  code: string; detail: any; status: number;
  constructor(code: string, status = 0, detail?: unknown) { super(say(code)); this.code = code; this.status = status; this.detail = detail; }
}

async function call<T>(path: string, init: RequestInit = {}): Promise<T> {
  const res = await fetch('/api' + path, { ...init, signal: AbortSignal.timeout(15000), headers: { 'x-ams': '1', ...init.headers } })
    .catch(() => { throw new ApiError('offline'); });
  const body = await res.json().catch(() => null);
  if (res.status === 401 && path !== '/login') window.dispatchEvent(new Event('ams-login'));
  if (!res.ok || !body) throw new ApiError(body?.error ?? 'server', res.status, body?.detail);
  return body;
}
export const api = {
  get: <T>(path: string) => call<T>(path),
  post: <T = unknown>(path: string, body: unknown = {}) =>
    call<T>(path, { method: 'POST', body: JSON.stringify(body), headers: { 'content-type': 'application/json' } }),
};
export const messageOf = (e: unknown) => e instanceof ApiError ? e.message : say('server');
