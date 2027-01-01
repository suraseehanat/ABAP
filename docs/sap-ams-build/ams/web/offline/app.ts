// Lets the app itself open without a network: a service worker (web/public/sw.js) and a copy of all the files of the app.
import { ApiError } from '../api.ts';

let kept: Promise<void> | undefined;
/** Once in the life of a page is enough. */
export const keepApp = () => kept ??= copyFiles().catch(async () => {
  kept = undefined;                                   // the next list tries again
  if (!await olderCopy()) throw new ApiError('app_not_kept');
});
/** The page is stored after its files, and only then the old files are deleted. So a page that is there
 *  opens, whatever went wrong this time. */
const olderCopy = async () =>
  await navigator.serviceWorker?.getRegistration() && await caches.match('/');

/** Copies the version that is on the server now. Called with the list, because then the counter is about to leave the network. */
async function copyFiles() {
  if (!import.meta.env.PROD) return;
  await navigator.serviceWorker.register('/sw.js');   // fails without https, except on localhost
  await navigator.serviceWorker.ready;
  const fresh = (path: string) => fetch(path, { cache: 'no-store' });
  const files: string[] = await (await fresh('/files.json')).json();      // written by the build, see vite.config.ts
  const page = await fresh('/'), html = await page.clone().text();
  if (!named(html).every(f => files.includes(f))) throw new Error('a new version came out in between');

  const copy = await caches.open('ams-app');
  await copy.addAll(files);
  await copy.put('/', page);                          // after its files: a page without them would not open
  if (!named(document.head.innerHTML).every(f => files.includes(f))) return;          // this page still lives on the old files
  for (const { url } of await copy.keys()) if (!['/', ...files].includes(new URL(url).pathname)) await copy.delete(url);
}
/** The files a page asks for by itself. */
const named = (html: string) => html.match(/\/assets\/[\w.-]+/g) ?? [];

/** Asks the browser not to throw the lines away when the phone runs out of space. */
export const askToStay = async () => await navigator.storage?.persist?.() ?? false;

/** Safari deletes what a web page has stored after seven days without a visit. An app on the home screen is spared,
 *  but it does not see what was stored in Safari, so it has to be installed before the count starts. */
const iphone = () => /iPhone|iPad/.test(navigator.userAgent);
const installed = () => matchMedia('(display-mode: standalone)').matches;
export const shouldInstall = (stays: boolean) => !installed() && (iphone() || !stays);
