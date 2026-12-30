import { say } from '../shared/messages.ts';

/** An answer of the server that the user has to read. message is already in Thai. */
export class ApiError extends Error {
  code: string; detail: any; status: number;
  constructor(code: string, status = 0, detail?: unknown) {
    // Without a code of ours the web server in front has answered: 429 too many calls at once, 413 a big file.
    // They get words of their own, but the code stays server, because with that a phone sends its lines again.
    const front = code === 'server' && { 429: 'too_many', 413: 'too_big' }[status];
    super(say(front || code));
    this.code = code; this.status = status; this.detail = detail;
  }
}

async function call<T>(path: string, init: RequestInit = {}, patience = 15_000): Promise<T> {
  const headers = { 'x-ams': '1', ...init.headers };
  const res = await fetch('/api' + path, { ...init, headers, signal: AbortSignal.timeout(patience) })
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
  /** Sends one photo or paper. path says where it belongs, for example /items/M-000012/files?kind=รูปทั้งเครื่อง */
  upload: (path: string, file: Blob) =>
    call<{ fileId: number }>(path, { method: 'POST', body: file, headers: { 'content-type': file.type } }, 60_000),
};
export const messageOf = (e: unknown) => e instanceof ApiError ? e.message : say('server');
/** No network, or AMS is just being started again behind its web server: nobody has said no, so the phone goes on alone. */
export const noAnswer = (e: unknown) => e instanceof ApiError && (e.code === 'offline' || e.status >= 500);
