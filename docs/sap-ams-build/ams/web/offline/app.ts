// Lets the app itself open without a network: a service worker (web/public/sw.js) and a copy of the files this page uses.
import { ApiError } from '../api.ts';
import { makeReader } from '../pages/labels/reader.ts';

const COPY = 'ams-app';                               // the same name stands in sw.js

let kept: Promise<void> | undefined;
/** Once in the life of a page is enough: from then on the service worker sees every new file by itself. */
export const keepApp = () => kept ??= copyFiles().catch(() => { kept = undefined; throw new ApiError('app_not_kept'); });

/** Copies everything the page has loaded. Called with the list, because then the counter is about to leave the network. */
async function copyFiles() {
  if (!import.meta.env.PROD) return;
  await navigator.serviceWorker.register('/sw.js');   // fails without https, except on localhost
  await navigator.serviceWorker.ready;
  // these come only when the camera opens, when somebody types, when a bold word appears; in the hall that is too late
  const fonts = [...document.fonts].map(f => f.load());
  await Promise.all([makeReader(), import('@ui5/webcomponents/dist/features/InputComposition.js'), ...fonts]);

  const page = await fetch('/', { cache: 'no-store' });
  const html = await page.clone().text();
  const main = document.querySelector<HTMLScriptElement>('script[type=module][src]')!;
  if (!html.includes(new URL(main.src).pathname)) return;                // a newer version is out: copied once it is opened
  const files = loadedFiles();
  const copy = await caches.open(COPY);
  const old = await copy.match('/').then(r => r?.text());
  await copy.addAll(files);
  await copy.put('/', page);                          // after its files: a page without them would not open
  if (old && old !== html) await dropOthers(copy, ['/', ...files]);
}
const pathOf = (url: string) => new URL(url).pathname;
const loadedFiles = () => [...new Set(performance.getEntriesByType('resource').map(r => r.name)
  .filter(url => url.startsWith(location.origin + '/assets/')).map(pathOf))];
/** The files of the version before are not needed any more. */
async function dropOthers(copy: Cache, files: string[]) {
  for (const f of await copy.keys()) if (!files.includes(pathOf(f.url))) await copy.delete(f);
}

/** Asks the browser not to throw the lines away when the phone runs out of space. */
export const askToStay = () => navigator.storage?.persist?.() ?? Promise.resolve(false);

/** Safari deletes what a web page has stored after seven days without a visit. An app on the home screen is spared,
 *  but it does not see what was stored in Safari, so it has to be installed before the count starts. */
export const iphoneNotInstalled = () =>
  /iPhone|iPad/.test(navigator.userAgent) && !(navigator as { standalone?: boolean }).standalone;
