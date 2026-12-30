// Everything a browser test or a picture of the book needs: a simulated SAP,
// AMS at a scene of the story, and a phone or PC of somebody who is logged on.
//   const w = await world('painting');
//   const page = await w.open('count.a', '/count');
//   await see(page, 'รายการในโทรศัพท์ 61 ชิ้น'); await snap(page, 'list'); await w.stop();
import { spawn } from 'node:child_process';
import { mkdirSync, mkdtempSync } from 'node:fs';
import { createRequire } from 'node:module';
import net from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { cameraVideo } from './label.mjs';

const { chromium, devices } = createRequire(import.meta.url)('playwright');
const ROOT = join(import.meta.dirname, '..');
export const SHOTS = process.env.SHOTS;               // folder for pictures, empty = take none
if (SHOTS) mkdirSync(SHOTS, { recursive: true });
const TMP = mkdtempSync(join(tmpdir(), 'ams-'));

// ---------- the programs
const freePort = () => new Promise(ok => {
  const s = net.createServer().listen(0, '127.0.0.1', () => { const { port } = s.address(); s.close(() => ok(port)); });
});
/** A started program ends when its input ends. That pipe is cut whenever this program ends, also by an error or a kill. */
const ENDS_WITH_US = 'data:text/javascript,process.stdin.on("end",()=>process.exit()).resume()';
const start = (file, env, ready) => new Promise((ok, no) => {
  const p = spawn('node', ['--import', ENDS_WITH_US, file], { cwd: ROOT, env: { ...process.env, ...env } });
  let said = '';
  p.stdout.on('data', d => String(d).includes(ready) && ok(p));
  p.stderr.on('data', d => { said += d; if (process.env.VERBOSE) process.stderr.write(d); });
  p.on('exit', c => no(new Error(`${file} ended with ${c}\n${said}`)));
});

// Playwright listens to these signals too and would only close its browsers
for (const signal of ['SIGINT', 'SIGTERM', 'SIGHUP']) process.on(signal, () => process.exit(1));

const worlds = new Set();
let starting = 0;
// A script that is through without w.stop() would hang, because the browser is still open. (Whoever
// does not wait for his own work has a world that is just starting here, and is left alone.)
if (process.argv[1]) import(pathToFileURL(process.argv[1]).href).then(() => {
  if (!starting) for (const w of worlds) w.stop();
}, () => { });

/** AMS at a scene (story/scenes.ts), with its own simulated SAP on its own port. play: what happens
 *  after the scene, for a moment between two of them. It gets the database and story/helpers.ts:
 *    world('moved', { play: async p => {
 *      await p.sim('lock', { asset: '200012-0', user: 'AAUSER01' }); await p.round(p.db, '2027-02-15 15:15');
 *    } }) */
export async function world(scene = 'golive', options = {}) {
  starting++;
  try {
    const w = await build(scene, options);
    worlds.add(w);
    return w;
  } finally { starting--; }
}
async function build(scene, { sap = true, env = {}, play }) {
  const sapPort = await freePort(), port = await freePort(), ps = [], browsers = [];
  const url = `http://localhost:${port}`, sapUrl = `http://127.0.0.1:${sapPort}`;
  if (sap) ps.push(await start('mock-sap/server.mjs', { SAP_PORT: sapPort, ...env }, 'simulated SAP'));
  const ams = { PORT: port, SAP_URL: sapUrl, AMS_SCENE: scene, AMS_FILES: join(TMP, String(port)) };
  if (play) Object.assign(ams, await goOn(ams, play));
  ps.push(await start('server/index.ts', { ...ams, ...env }, 'AMS on'));

  const w = {
    url, sapUrl,
    /** A control call to the simulated SAP, for example sim('lock', { asset: '200012-0', user: 'AAUSER01' }). */
    sim: async (what, body = {}) =>
      (await fetch(`${sapUrl}/sim/${what}`, { method: 'POST', body: JSON.stringify(body) })).json(),
    /** A call to AMS without a browser. */
    as: (userId, password = 'demo') => caller(url, userId, password),
    /** A browser page of a logged-on user.
     *  device: 'phone' or 'pc', which may be lower with height. label: the tag the camera sees, name: the words beside it.
     *  clock: how many milliseconds this device is wrong. scripts: run in every page before AMS does.
     *  at: another address of the same AMS. */
    async open(userId, path = '/', {
      device = 'phone', height = 800, label, name = '', clock = 0, scripts = [], at = url,
    } = {}) {
      const browser = await chromium.launch({ args: await camera(label, name) });
      browsers.push(browser);
      const kind = device === 'phone' ? { ...devices['iPhone 13'], defaultBrowserType: undefined }
        : { viewport: { width: 1280, height }, deviceScaleFactor: 2 };
      const context = await browser.newContext({ ...kind, locale: 'th-TH', timezoneId: 'Asia/Bangkok' });
      await context.addInitScript(moveClock, await aheadOf(url) + clock);
      for (const script of scripts) await context.addInitScript(script);
      const page = await context.newPage();
      page.on('pageerror', e => { console.error('page error:', e.message); });
      if (userId) {
        const data = { userId, password: 'demo' }, headers = { 'x-ams': '1' };
        const r = await context.request.post(url + '/api/login', { data, headers });
        if (!r.ok()) throw new Error('login of ' + userId + ' failed');
      }
      await page.goto(at + path);
      await page.evaluate(() => document.fonts.ready);
      return page;
    },
    async stop() {
      worlds.delete(w);
      await Promise.all(browsers.map(b => b.close()));
      for (const p of ps) { p.removeAllListeners('exit'); p.kill(); }
    },
  };
  return w;
}

let story = Promise.resolve();
/** The story runs in this program, which has one clock and one SAP_URL: one world after the other. */
const goOn = ({ SAP_URL, AMS_FILES, AMS_SCENE }, play) => story = story.catch(() => { }).then(async () => {
  Object.assign(process.env, { SAP_URL, AMS_FILES });
  const [{ migrate, openDb }, { now }, scenes, helpers] = await Promise.all(
    ['server/db.ts', 'server/clock.ts', 'story/scenes.ts', 'story/helpers.ts'].map(f => import('../' + f)));
  const AMS_DATA = mkdtempSync(join(TMP, 'data-')), db = await openDb('', AMS_DATA);
  await migrate(db);
  await scenes.play(db, AMS_SCENE);
  await play({ db, ...helpers });
  await db.close();
  return { AMS_DATA, AMS_SCENE: '', AMS_NOW: now().toISOString() };
});

async function caller(url, userId, password) {
  const head = { 'x-ams': '1', 'content-type': 'application/json' };
  const send = (method, path, body, more) =>
    fetch(`${url}/api${path}`, { method, headers: { ...head, ...more }, body: body && JSON.stringify(body) });
  const cookie = (await send('POST', '/login', { userId, password })).headers.get('set-cookie')?.split(';')[0];
  const call = async (method, path, body) => {
    const r = await send(method, path, body, { cookie });
    return { status: r.status, body: await r.json().catch(() => null) };
  };
  return { get: path => call('GET', path), post: (path, body = {}) => call('POST', path, body) };
}

// ---------- the phone
/** Chromium plays a video as its camera. */
async function camera(label, name) {
  const args = ['--use-fake-ui-for-media-stream', '--use-fake-device-for-media-stream'];
  if (!label) return args;
  const maker = await chromium.launch(), file = join(mkdtempSync(join(TMP, 'camera-')), label + '.y4m');
  await cameraVideo(maker, file, `https://tag.example.com/${label}`, label, name);
  await maker.close();
  return [...args, `--use-file-for-fake-video-capture=${file}`];
}
/** AMS stands at the time of the scene and says so in every answer. */
const aheadOf = async url => Date.parse((await fetch(url + '/api/me')).headers.get('date')) - Date.now();
/** The phone shows the time of the scene too. Only the date is moved: with
 *  the clock of Playwright the timers of the browser would not be real either. */
function moveClock(by) {
  window.clockBy = by;
  const now = Date.now.bind(Date);
  window.Date = class extends Date {
    constructor(...at) { super(...(at.length ? at : [now() + window.clockBy])); }
    static now() { return now() + window.clockBy; }
  };
}

// ---------- what a test does with a page
export const see = (page, text, timeout = 8000) => page.getByText(text, { exact: false }).first().waitFor({ timeout });
export const tap = (page, text) => page.getByText(text, { exact: true }).last().click();
/** Saves a picture for the book as SHOTS/name.png. With { fullPage: true } the
 *  screen grows to the whole page first, so that the buttons stand at its end. */
export async function snap(page, name, options = {}) {
  if (!SHOTS) return;
  const { width, height } = page.viewportSize();
  if (options.fullPage) await page.setViewportSize({ width, height: await page.evaluate(() => document.body.scrollHeight) });
  await page.waitForTimeout(350);
  await page.screenshot({ path: join(SHOTS, name + '.png'), animations: 'disabled', ...options });
  if (options.fullPage) await page.setViewportSize({ width, height });
}
/** Runs named tests side by side and ends the program with their result. ONLY=text runs a part. */
export async function run(tests, width = 3) {
  const todo = Object.entries(tests).filter(([t]) => !process.env.ONLY || t.includes(process.env.ONLY));
  let bad = 0;
  await Promise.all(Array.from({ length: width }, async () => {
    for (let next; (next = todo.shift());) {
      const [t, f] = next, t0 = Date.now();
      try {
        const note = await f();
        console.log('ok  ', t, note ? `(${note})` : '', `${Date.now() - t0} ms`);
      } catch (e) {
        bad++;
        console.log('FAIL', t, '\n     ', e.message.split('\n').slice(0, 9).join('\n      '));
      }
    }
  }));
  process.exit(bad ? 1 : 0);
}
