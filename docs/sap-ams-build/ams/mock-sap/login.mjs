// Who may come in: the technical user by password or by client certificate, and a POST only with the token of its session.
import { randomBytes } from 'node:crypto';
import { GatewayError } from './errors.mjs';

const user = process.env.SAP_USER || 'AMSRFC01', password = process.env.SAP_PASSWORD || 'demo';
const basic = 'Basic ' + Buffer.from(`${user}:${password}`).toString('base64');
const ASK = { 'www-authenticate': 'Basic realm="SAP NetWeaver Application Server [S4D/100]"' };
const COOKIE = 'SAP_SESSIONID_S4D_100';
const tokens = new Map();                             // session -> its token

export function login(req) {
  const certificate = req.socket.authorized && req.socket.getPeerCertificate().subject?.CN;      // SAP maps it to a user
  if (certificate !== user && req.headers.authorization !== basic) throw new GatewayError(401, null, 'Logon failed', ASK);
}

/** Without a token of the session a foreign web page could send a POST in the user's name. Returns headers for the answer. */
export function csrf(req) {
  const session = new RegExp(`${COOKIE}=([\\w-]+)`).exec(req.headers.cookie ?? '')?.[1];
  const token = req.headers['x-csrf-token'] ?? '';
  if (req.method === 'POST') {
    if (token && tokens.get(session) === token) return {};
    throw new GatewayError(403, null, 'CSRF token validation failed', { 'x-csrf-token': 'Required' });
  }
  if (token.toLowerCase() !== 'fetch') return {};
  const id = tokens.has(session) ? session : randomBytes(16).toString('hex');
  if (!tokens.has(id)) tokens.set(id, randomBytes(16).toString('base64url'));
  return { 'x-csrf-token': tokens.get(id), 'set-cookie': `${COOKIE}=${id}; path=/; HttpOnly` };
}
