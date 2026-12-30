// Everything a browser test or a picture of the book needs: a simulated SAP, AMS at a scene of the story, a logged-on phone or PC.
import { spawn } from 'node:child_process';
import { mkdirSync, mkdtempSync } from 'node:fs';
import net from 'node:net';
import { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { cameraVideo } from './label.mjs';

const { chromium, devices } = createRequire(import.meta.url)('playwright');
const ROOT = join(import.meta.dirname, '..');
export const SHOTS = process.env.SHOTS;               // folder for pictures, empty = take none
if (SHOTS) mkdirSync(SHOTS, { recursive: true });
const TMP = mkdtempSync(join(tmpdir(), 'ams-'));

const freePort = () => new Promise(ok => { const s = net.createServer().listen(0, '127.0.0.1', () => { const { port } = s.address(); s.close(() => ok(port)); }); });
const start = (args, env, ready) => new Promise((ok, no) => {
  const p = spawn('node', args, { cwd: ROOT, env: { ...process.env, ...env } });
  process.on('exit', () => p.kill());                // also when a test forgot to stop its world
  p.stdout.on('data', d => String(d).includes(ready) && ok(p));
  p.stderr.on('data', d => process.env.VERBOSE && process.stderr.write(d));
  p.on('exit', c => no(new Error(`${args[0]} ended with ${c}`)));
});

/** AMS at a scene (story/scenes.ts), with its own simulated SAP on its own port. */
export async function world(scene = 'golive', { sap = true, env = {} } = {}) {
  const sapPort = await freePort(), port = await freePort(), ps = [], SAP_URL = `http://127.0.0.1:${sapPort}`;
  if (sap) ps.push(await start(['mock-sap/server.mjs'], { SAP_PORT: sapPort, ...env }, 'simulated SAP'));
  ps.push(await start(['server/index.ts'], { PORT: port, SAP_URL, AMS_SCENE: scene, AMS_FILES: join(TMP, String(port)), ...env }, 'AMS on'));
  const url = `http://localhost:${port}`, browsers = [];
  return {
    url, sapUrl: SAP_URL,
    /** A control call to the simulated SAP, for example sim('lock', { asset: '200012-0', user: 'AAUSER01' }). */
    sim: async (what, body = {}) => (await fetch(`${SAP_URL}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) })).json(),
    /** A call to AMS without a browser. */
    as: async (userId, password = 'demo') => {
      const head = { 'x-ams': '1', 'content-type': 'application/json' };
      const r = await fetch(url + '/api/login', { method: 'POST', headers: head, body: JSON.stringify({ userId, password }) });
      const cookie = r.headers.get('set-cookie')?.split(';')[0];
      const call = async (method, path, body) => { const x = await fetch(url + '/api' + path, { method, headers: { ...head, cookie }, body: body && JSON.stringify(body) }); return { status: x.status, body: await x.json().catch(() => null) }; };
      return { get: p => call('GET', p), post: (p, b = {}) => call('POST', p, b) };
    },
    /** A browser page of a logged-on user. device: 'phone' or 'pc'. label: the tag the camera sees. */
    async open(userId, path = '/', { device = 'phone', label, name = '' } = {}) {
      const args = ['--use-fake-ui-for-media-stream', '--use-fake-device-for-media-stream'];
      if (label) {
        const maker = await chromium.launch(), file = join(TMP, `${label}-${port}.y4m`);
        await cameraVideo(maker, file, `https://tag.example.com/${label}`, label, name); await maker.close();
        args.push(`--use-file-for-fake-video-capture=${file}`);
      }
      const browser = await chromium.launch({ args }); browsers.push(browser);
      const kind = device === 'phone' ? { ...devices['iPhone 13'], defaultBrowserType: undefined } : { viewport: { width: 1280, height: 800 }, deviceScaleFactor: 2 };
      const context = await browser.newContext({ ...kind, locale: 'th-TH', timezoneId: 'Asia/Bangkok' });
      const page = await context.newPage();
      page.on('pageerror', e => { console.error('page error:', e.message); });
      if (userId) {
        const r = await context.request.post(url + '/api/login', { data: { userId, password: 'demo' }, headers: { 'x-ams': '1' } });
        if (!r.ok()) throw new Error('login of ' + userId + ' failed');
      }
      await page.goto(url + path); await page.evaluate(() => document.fonts.ready);
      return page;
    },
    async stop() { await Promise.all(browsers.map(b => b.close())); for (const p of ps) { p.removeAllListeners('exit'); p.kill(); } },
  };
}
export const see = (page, text, timeout = 8000) => page.getByText(text, { exact: false }).first().waitFor({ timeout });
export const tap = (page, text) => page.getByText(text, { exact: true }).last().click();
/** Saves a picture for the book as SHOTS/name.png. */
export async function snap(page, name, options = {}) {
  if (!SHOTS) return;
  await page.waitForTimeout(350);
  await page.screenshot({ path: join(SHOTS, name + '.png'), animations: 'disabled', ...options });
}
/** Runs named tests side by side and ends the program with their result. ONLY=text runs a part. */
export async function run(tests, width = 3) {
  const todo = Object.entries(tests).filter(([t]) => !process.env.ONLY || t.includes(process.env.ONLY)); let bad = 0;
  await Promise.all(Array.from({ length: width }, async () => {
    for (let next; (next = todo.shift());) {
      const [t, f] = next, t0 = Date.now();
      try { const note = await f(); console.log('ok  ', t, note ? `(${note})` : '', `${Date.now() - t0} ms`); }
      catch (e) { bad++; console.log('FAIL', t, '\n     ', e.message.split('\n').slice(0, 3).join('\n      ')); }
    }
  }));
  process.exit(bad ? 1 : 0);
}
